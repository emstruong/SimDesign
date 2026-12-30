context('time limits and workers')

test_that('max_time interrupts are not retried without a time limit', {
  library(SimDesign)

  Design <- createDesign(N = 10)
  Generate <- function(condition, fixed_objects) rnorm(condition$N)
  # the loop supplies the interpreter checkpoints that a time limit needs in
  # order to interrupt (a single long Sys.sleep() cannot be interrupted)
  AnaLong <- function(condition, dat, fixed_objects) {
    for (i in 1:100) {
      Sys.sleep(0.05)
      invisible(sum(rnorm(10)))
    }
    c(m = mean(dat))
  }
  Summarise <- function(condition, results, fixed_objects) {
    c(mu = mean(results[, "m"]))
  }

  # the 5 s replications must be stopped by the 1 s budget rather than caught
  # as an analyse() error and run again without a limit
  t0 <- proc.time()[3L]
  expect_error(
    suppressWarnings(runSimulation(
      Design,
      replications = 3,
      generate = Generate,
      analyse = AnaLong,
      summarise = Summarise,
      seed = 1,
      verbose = FALSE,
      progress = FALSE,
      control = list(max_time = 1)
    )),
    'max_time exceeded before any replication was evaluated'
  )
  expect_lt(proc.time()[3L] - t0, 4)
})

test_that('crashed mirai daemons terminate the condition rather than hang', {
  skip_if_not_installed('mirai')
  skip_on_os('windows')

  Design <- createDesign(N = 10)
  Generate <- function(condition, fixed_objects) rnorm(condition$N)
  Crash <- function(condition, dat, fixed_objects) {
    tools::pskill(Sys.getpid(), tools::SIGKILL)
    c(m = mean(dat))
  }
  Summarise <- function(condition, results, fixed_objects) colMeans(results)

  res <- suppressWarnings(runSimulation(
    Design,
    replications = 20,
    generate = Generate,
    analyse = Crash,
    summarise = Summarise,
    parallel = TRUE,
    ncores = 2,
    verbose = FALSE,
    progress = FALSE
  ))
  expect_true(grepl('a worker failed', res$FATAL_TERMINATION))
})

test_that('parallel arrays export functions defined outside of .GlobalEnv', {
  # gen_helper() lives in the test_that() frame rather than .GlobalEnv, and is
  # not visible from the frame in which runSimulation() exports it
  Design <- createDesign(N = c(10, 20))
  gen_helper <- function(N) rnorm(N)
  Generate <- function(condition, fixed_objects) gen_helper(condition$N)
  Analyse <- function(condition, dat, fixed_objects) c(mean = mean(dat))
  Summarise <- function(condition, results, fixed_objects) {
    c(mu = mean(results[, "mean"]))
  }

  tmpdir <- tempfile()
  dir.create(tmpdir)
  owd <- setwd(tmpdir)
  on.exit(setwd(owd), add = TRUE)
  for (use_mirai in c(TRUE, FALSE)) {
    arr <- runArraySimulation(
      Design,
      replications = 2,
      generate = Generate,
      analyse = Analyse,
      summarise = Summarise,
      iseed = 1234,
      arrayID = 1,
      filename = 'arr',
      parallel = TRUE,
      ncores = 2,
      verbose = FALSE,
      control = list(use_mirai = use_mirai)
    )
    expect_true(is.finite(arr$mu))
    SimClean(dir())
  }
})

# run a small simulation, where nap() can be interrupted by a time limit
nap <- function(seconds) {
  for (i in seq_len(seconds * 50)) {
    Sys.sleep(0.02)
  }
}
run_small <- function(analyse, replications = 1, N = 10, ...) {
  runSimulation(
    createDesign(N = N),
    replications = replications,
    generate = function(condition, fixed_objects) rnorm(condition$N),
    analyse = analyse,
    summarise = function(condition, results, fixed_objects) colMeans(results),
    seed = seq_along(N),
    verbose = FALSE,
    progress = FALSE,
    ...
  )
}

test_that('max_time ends a replication that catches the interruption', {
  caught <- function(condition, dat, fixed_objects) {
    tryCatch(nap(3), error = function(e) NULL)
    c(m = mean(dat))
  }
  rethrown <- function(condition, dat, fixed_objects) {
    tryCatch(nap(3), error = function(e) stop('no convergence'))
    c(m = mean(dat))
  }
  long <- function(condition, dat, fixed_objects) {
    nap(3)
    c(m = mean(dat))
  }
  for (analyse in list(
    caught,
    rethrown,
    list(a = long, b = long),
    list(a = caught, b = long),
    list(a = rethrown, b = long)
  )) {
    time <- system.time(expect_error(
      suppressWarnings(run_small(analyse, control = list(max_time = 1))),
      'max_time exceeded before any replication was evaluated'
    ))
    expect_lt(time[3L], 2.5)
  }
})

test_that('max_time does not count the CPU time of child processes', {
  skip_on_os('windows')
  # a child that used 2 s of CPU time, which counts from when it is closed
  code <- shQuote('while (sum(proc.time()[1:2]) < 2) {}; cat("done\\n")')
  rscript <- file.path(R.home('bin'), 'Rscript')
  child <- pipe(paste(rscript, '-e', code), open = 'r')
  expect_equal(readLines(child), 'done')
  Analyse <- function(condition, dat, fixed_objects) {
    close(child)
    nap(0.2)
    c(m = mean(dat))
  }
  res <- run_small(Analyse, control = list(max_time = 1.8))
  expect_equal(res$REPLICATIONS, 1)
})

test_that('time limits set within analyse() are ordinary errors', {
  counter <- new.env()
  Analyse <- function(condition, dat, fixed_objects) {
    counter$tries <- counter$tries + 1
    if (counter$tries == 1) {
      setTimeLimit(elapsed = 0.2, transient = TRUE)
      nap(1)
    }
    c(m = mean(dat))
  }
  other <- function(condition, dat, fixed_objects) {
    if (counter$tries == 1) {
      stop('other error')
    }
    c(m = mean(dat))
  }
  for (max_time in c(Inf, 30)) {
    counter$tries <- 0
    res <- run_small(Analyse, control = list(max_time = max_time))
    expect_equal(c(res$REPLICATIONS, res$ERRORS), c(1, 1))
    # the other analysis functions are still evaluated
    counter$tries <- 0
    res <- run_small(
      list(a = Analyse, b = other),
      control = list(max_time = max_time)
    )
    expect_match(names(SimExtract(res, 'errors')), 'other error', all = FALSE)
  }
})

test_that('fork clusters survive objects left over from mirai', {
  skip_if_not_installed('mirai')
  skip_on_os('windows')
  Analyse <- function(condition, dat, fixed_objects) {
    gc()
    c(m = mean(dat))
  }
  run_small(Analyse, replications = 4, parallel = TRUE, ncores = 2)
  res <- run_small(
    Analyse,
    replications = 4,
    parallel = TRUE,
    ncores = 2,
    control = list(use_mirai = FALSE, type = 'FORK')
  )
  expect_false('FATAL_TERMINATION' %in% names(res))
})

test_that('the other design rows are returned when workers die', {
  skip_if_not_installed('mirai')
  skip_on_os('windows')
  run <- function(kill, ...) {
    Analyse <- function(condition, dat, fixed_objects) {
      if (condition$N == 20 && condition$REPLICATION %in% fixed_objects) {
        # the workers do not die at the same time
        nap(if (condition$REPLICATION == 1) 0 else 1)
        tools::pskill(Sys.getpid(), tools::SIGKILL)
      }
      c(m = mean(dat))
    }
    res <- suppressWarnings(run_small(
      Analyse,
      replications = 8,
      N = c(10, 20, 30),
      fixed_objects = kill,
      parallel = TRUE,
      ncores = 2,
      control = list(include_replication_index = TRUE, ...)
    ))
    is.finite(res$m)
  }
  # the second row is lost, and the third one when there are no workers left (the
  # chunks of a mirai row are cancelled when the first worker dies)
  expect_equal(run(kill = 1), c(TRUE, FALSE, TRUE))
  expect_equal(run(kill = 1:8)[1:2], c(TRUE, FALSE))
  expect_equal(
    run(kill = 1:8, use_mirai = FALSE, type = 'PSOCK'),
    c(TRUE, FALSE, FALSE)
  )
})
