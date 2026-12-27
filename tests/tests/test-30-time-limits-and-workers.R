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
