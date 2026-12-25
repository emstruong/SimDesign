context('SimCollect rows')

test_that('SimCollect keeps design rows separate', {
    library(SimDesign)
    owd <- setwd(
        tempfile('collect') |>
            (\(d) {
                dir.create(d)
                d
            })()
    )
    on.exit(setwd(owd))

    Design <- createDesign(N = c(10, 20, 30))
    Generate <- function(condition, fixed_objects) condition$N
    Analyse <- function(condition, dat, fixed_objects) c(m = dat)
    Summarise <- function(condition, results, fixed_objects) {
        c(mean = mean(results$m), sd = sd(results$m), n = nrow(results))
    }
    run <- function(
        filename,
        replications,
        design = Design,
        analyse = Analyse,
        summarise = Summarise
    ) {
        runSimulation(
            design,
            replications = replications,
            generate = Generate,
            analyse = analyse,
            summarise = summarise,
            verbose = FALSE,
            save = FALSE,
            filename = filename
        )
    }
    check <- function(final, n) {
        expect_equal(final$mean, c(10, 20, 30))
        expect_equal(final$sd, c(0, 0, 0))
        expect_equal(final$n, n)
        expect_equal(final$REPLICATIONS, n)
        results <- SimResults(final)
        expect_equal(results$m, results$N)
        expect_equal(results$N, rep(c(10, 20, 30), times = n))
    }

    for (i in 1:4) {
        run(paste0('full', i), replications = 5)
    }
    check(SimCollect(files = paste0('full', 1:2, '.rds')), rep(10, 3))
    check(SimCollect(files = paste0('full', 1:3, '.rds')), rep(15, 3))

    # collecting collected files
    SimCollect(files = paste0('full', 1:2, '.rds'), filename = 'c1.rds')
    SimCollect(files = paste0('full', 3:4, '.rds'), filename = 'c2.rds')
    check(SimCollect(files = c('c1.rds', 'c2.rds')), rep(20, 3))

    # unequal replications within a file
    run('unequal', replications = c(5, 2, 3))
    expect_warning(
        final <- SimCollect(files = c('full1.rds', 'unequal.rds')),
        'same number of REPLICATIONS'
    )
    check(final, c(10, 7, 8))
    missed <- suppressMessages(
        SimCollect(files = c('full1.rds', 'unequal.rds'), check.only = TRUE)
    )
    expect_equal(missed$N, c(20, 30))
    expect_equal(missed$MISSED_REPLICATIONS, c(3, 2))

    # list results
    Analyse_list <- function(condition, dat, fixed_objects) {
        list(m = dat, x = 'a')
    }
    Summarise_list <- function(condition, results, fixed_objects) {
        m <- sapply(results, \(x) x$m)
        c(mean = mean(m), sd = sd(m), n = length(m))
    }
    run('list1', 5, analyse = Analyse_list, summarise = Summarise_list)
    run('list2', c(5, 2, 3), analyse = Analyse_list, summarise = Summarise_list)
    final <- suppressWarnings(SimCollect(files = c('list1.rds', 'list2.rds')))
    expect_equal(final$mean, c(10, 20, 30))
    expect_equal(final$n, c(10, 7, 8))
    expect_equal(unname(lengths(SimResults(final))), c(10, 7, 8))

    # summarise() returning a list
    Summarise2 <- function(condition, results, fixed_objects) {
        list(mean = mean(results$m), n = nrow(results))
    }
    run('sum1', 5, summarise = Summarise2)
    run('sum2', 5, summarise = Summarise2)
    final <- SimCollect(files = c('sum1.rds', 'sum2.rds'))
    expect_equal(sapply(final$SUMMARISE, \(x) x$mean), c(10, 20, 30))
    expect_equal(sapply(final$SUMMARISE, \(x) x$n), rep(10, 3))

    # single design row with unequal replications and list results
    run(
        'one1',
        5,
        design = createDesign(N = 20),
        analyse = Analyse_list,
        summarise = Summarise_list
    )
    run(
        'one2',
        3,
        design = createDesign(N = 20),
        analyse = Analyse_list,
        summarise = Summarise_list
    )
    final <- SimCollect(files = c('one1.rds', 'one2.rds'))
    expect_equal(c(final$mean, final$n, final$REPLICATIONS), c(20, 8, 8))
    expect_equal(length(SimResults(final)), 8)

    # array jobs with list results, including collecting the collected files
    for (dir in c('a1', 'a2')) {
        for (id in 1:3) {
            runArraySimulation(
                Design,
                replications = c(5, 2, 3),
                generate = Generate,
                analyse = Analyse_list,
                summarise = Summarise_list,
                iseed = 1,
                arrayID = id,
                dirname = dir,
                filename = 'job',
                verbose = FALSE
            )
        }
    }
    f1 <- suppressWarnings(SimCollect(dir = 'a1', filename = 'ca1.rds'))
    f2 <- suppressWarnings(SimCollect(dir = 'a2', filename = 'ca2.rds'))
    expect_equal(f1$n, c(5, 2, 3))
    final <- suppressWarnings(SimCollect(files = c('ca1.rds', 'ca2.rds')))
    expect_equal(final$mean, c(10, 20, 30))
    expect_equal(final$n, c(10, 4, 6))
})
