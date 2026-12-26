context('max_time cutoff')

test_that('max_time', {
    library(SimDesign)
    owd <- setwd(
        tempfile('max_time') |>
            (\(d) {
                dir.create(d)
                d
            })()
    )
    on.exit(setwd(owd))

    # CPU-bound pause, which unlike Sys.sleep() is always interruptible
    busy <- function(sec) {
        start <- proc.time()[3L]
        while (proc.time()[3L] - start < sec) {
            for (i in 1:100) {
                sqrt(i)
            }
        }
    }
    Design <- createDesign(N = c(10, 20, 30))
    Generate <- function(condition, fixed_objects) condition$N
    Analyse <- function(condition, dat, fixed_objects) {
        fixed_objects$busy(0.05)
        c(m = dat)
    }
    Summarise <- function(condition, results, fixed_objects) {
        c(mean = mean(results$m), n = nrow(results))
    }
    fo <- list(busy = busy)

    # row 2 is cut off
    cut_off <- suppressWarnings(
        runSimulation(
            Design,
            replications = 20,
            generate = Generate,
            analyse = Analyse,
            summarise = Summarise,
            fixed_objects = fo,
            verbose = FALSE,
            filename = 'sim',
            seed = 1:3,
            control = list(max_time = 1.5)
        )
    )
    expect_equal(nrow(cut_off), 2L)
    expect_equal(cut_off$REPLICATIONS[1L], 20)
    expect_true(cut_off$REPLICATIONS[2L] < 20)
    expect_equal(cut_off$REPLICATIONS, cut_off$n)
    # the timeout is not a simulation error
    expect_null(cut_off$ERRORS)

    # unequal replications are kept with their own row
    re <- reSummarise(Summarise, results = cut_off)
    expect_equal(re$mean, c(10, 20))
    expect_equal(re$n, cut_off$REPLICATIONS)

    # resuming completes the row that was cut off
    resumed <- runSimulation(
        Design,
        replications = 20,
        generate = Generate,
        analyse = Analyse,
        summarise = Summarise,
        fixed_objects = fo,
        verbose = FALSE,
        filename = 'sim',
        seed = 1:3
    )
    expect_equal(resumed$REPLICATIONS, rep(20, 3))
    expect_equal(resumed$mean, c(10, 20, 30))
    expect_equal(nrow(SimResults(resumed)), 60)

    # saved replications of the row that was cut off are not evaluated again
    run <- function(...) {
        runSimulation(
            Design,
            replications = 20,
            generate = Generate,
            analyse = function(condition, dat, fixed_objects) {
                cat(dat, '\n', file = 'log', append = TRUE)
                Analyse(condition, dat, fixed_objects)
            },
            summarise = Summarise,
            fixed_objects = fo,
            verbose = FALSE,
            filename = 'checkpoint',
            seed = 1:3,
            save_details = list(checkpoint = 2),
            ...
        )
    }
    cut_off <- suppressWarnings(run(control = list(max_time = 1.5)))
    unlink('log')
    resumed <- run()
    expect_equal(resumed$REPLICATIONS, rep(20, 3))
    evaluated <- sum(scan('log', quiet = TRUE) == 20)
    expect_equal(evaluated, 20 - cut_off$REPLICATIONS[2L])
    expect_length(dir(pattern = 'SIMDESIGN-TEMP'), 0)

    # no redraws after max_time, including within lists of analyse functions
    slow <- function(condition, dat, fixed_objects) {
        fixed_objects$busy(0.8)
        c(m = 1)
    }
    start <- proc.time()[3L]
    res <- suppressWarnings(
        runSimulation(
            Design[1, ],
            replications = 3,
            generate = Generate,
            analyse = list(a = slow, b = slow, c = slow),
            fixed_objects = fo,
            verbose = FALSE,
            save = FALSE,
            summarise = function(condition, results, fixed_objects) {
                colMeans(results)
            },
            control = list(max_time = 2.8)
        )
    )
    elapsed <- proc.time()[3L] - start
    expect_equal(res$REPLICATIONS, 1)
    expect_null(res$ERRORS)
    expect_true(elapsed < 3.6)

    # genuine errors are still recorded and redrawn
    count <- new.env()
    count$n <- 0
    res <- runSimulation(
        Design[1, ],
        replications = 3,
        generate = Generate,
        analyse = function(condition, dat, fixed_objects) {
            count$n <- count$n + 1
            if (count$n == 2) {
                stop('genuine')
            }
            c(m = 1)
        },
        summarise = Summarise,
        verbose = FALSE,
        save = FALSE,
        control = list(max_time = 60)
    )
    expect_equal(res$REPLICATIONS, 3)
    expect_equal(res$ERRORS, 1)
})

test_that('max_time SimSolve', {
    library(SimDesign)
    Design <- createDesign(N = NA)
    Generate <- function(condition, fixed_objects) rnorm(condition$N, 0.5)
    Summarise <- function(condition, results, fixed_objects) {
        mean(unlist(results) < 0.05)
    }
    solve <- function(as, max_time = 0.15, ...) {
        count <- new.env()
        count$n <- 0
        out <- suppressWarnings(
            SimSolve(
                Design,
                b = 0.8,
                interval = c(10, 100),
                generate = Generate,
                analyse = function(condition, dat, fixed_objects) {
                    Sys.sleep(0.01)
                    ret <- as(t.test(dat)$p.value)
                    count$n <- count$n + 1
                    ret
                },
                summarise = Summarise,
                integer = TRUE,
                verbose = FALSE,
                check.interval = FALSE,
                control = list(max_time = max_time),
                ...
            )
        )
        list(root = attr(out, 'roots')[[1L]], n = count$n)
    }
    maxiter <- 17L
    for (as in list(\(p) c(p = p), \(p) p, \(p) data.frame(p = p), \(p) {
        list(p = p)
    })) {
        ret <- solve(as, maxiter = maxiter)
        reps <- sapply(ret$root$stored_history, \(x) x$reps)
        expect_equal(length(reps), maxiter)
        expect_true(all(reps < 50))
        expect_equal(reps, lengths(ret$root$stored_results))
        expect_equal(ret$root$total.replications, sum(reps))
        # a replication may finish just as max_time is reached
        expect_true(ret$n - sum(reps) <= maxiter)
    }

    # unaffected when max_time is not reached
    ret <- solve(
        \(p) c(p = p),
        max_time = 60,
        maxiter = 6L,
        replications = list(burnin.iter = 5L, burnin.reps = 5L)
    )
    expect_equal(ret$root$total.replications, ret$n)

    ret <- solve(
        \(p) c(p = p),
        maxiter = 20L,
        method = 'bisection',
        replications = 50L
    )
    expect_true(ret$root$total.replications <= ret$n)
    expect_true(ret$root$total.replications < 50 * ret$root$iter)
})

test_that('max_time reached while the time limit is reset', {
    library(SimDesign)
    # emulates the time limit being reached within the on.exit() call of
    # with_time_limit(), where the error is no longer caught
    count <- new.env()
    count$n <- 0
    testthat::local_mocked_bindings(
        with_time_limit = function(expr, timeout, ...) {
            count$n <- count$n + 1
            if (count$n < 4) {
                return(expr)
            }
            Sys.sleep(timeout + 0.01)
            stop('reached elapsed time limit')
        },
        .package = 'SimDesign'
    )
    res <- suppressWarnings(
        runSimulation(
            createDesign(N = 10),
            replications = 10,
            generate = function(condition, fixed_objects) 1,
            analyse = function(condition, dat, fixed_objects) c(m = 1),
            summarise = function(condition, results, fixed_objects) {
                c(n = nrow(results))
            },
            verbose = FALSE,
            save = FALSE,
            control = list(max_time = 0.5)
        )
    )
    expect_null(res$FATAL_TERMINATION)
    expect_equal(res$n, 3)
    expect_equal(res$REPLICATIONS, 3)
})
