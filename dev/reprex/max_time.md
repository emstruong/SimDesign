# Replications cut off by max_time

Output of [`max_time.R`](max_time.R).

## Before

``` r
# Replications cut off by max_time. Takes around 20 seconds to run.
library(SimDesign)
setwd(tempdir())

# 1. SimSolve(): the recorded replications should equal those evaluated
solved <- suppressWarnings(SimSolve(
    createDesign(N = NA),
    b = 0.8,
    interval = c(10, 100),
    generate = function(condition, fixed_objects) rnorm(condition$N, 0.5),
    analyse = function(condition, dat, fixed_objects) {
        Sys.sleep(0.02)
        data.frame(p = t.test(dat)$p.value)
    },
    summarise = function(condition, results, fixed_objects) {
        mean(results$p < 0.05)
    },
    integer = TRUE,
    maxiter = 18,
    verbose = FALSE,
    control = list(max_time = 0.4)
))
root <- attr(solved, 'roots')[[1]]
c(
    recorded = root$total.replications,
    evaluated = sum(!is.na(unlist(root$stored_results)))
)
#>  recorded evaluated 
#>       930       336

Design <- createDesign(N = c(10, 20, 30))
Generate <- function(condition, fixed_objects) condition$N
Summarise <- function(condition, results, fixed_objects) {
    c(mean = mean(results$m))
}

# 2. The timeout should not be listed as a simulation error, and the simulation
#    should stop after 3 seconds rather than redraw the second replication
res <- suppressWarnings(runSimulation(
    Design[1, ],
    replications = 5,
    generate = Generate,
    analyse = function(condition, dat, fixed_objects) {
        start <- proc.time()[3]
        while (proc.time()[3] - start < 2) {
            sqrt(2)
        }
        c(m = dat)
    },
    summarise = Summarise,
    verbose = FALSE,
    save = FALSE,
    control = list(max_time = 3)
))
as.data.frame(res)[, intersect(
    c('N', 'REPLICATIONS', 'ERRORS', 'SIM_TIME'),
    names(res)
)]
#>    N REPLICATIONS ERRORS SIM_TIME
#> 1 10            2      1    5.015

# 3. Resuming should bring every row to 20 replications. Repeated, as this
#    depended on where in the replication the timeout landed
run <- function(...) {
    runSimulation(
        Design,
        replications = 20,
        generate = Generate,
        analyse = function(condition, dat, fixed_objects) {
            Sys.sleep(0.02)
            c(m = dat)
        },
        summarise = Summarise,
        verbose = FALSE,
        seed = 1:3,
        filename = 'sim',
        ...
    )
}
sapply(1:5, function(i) {
    suppressWarnings(run(control = list(max_time = 0.7)))
    run()$REPLICATIONS
})
#>      [,1] [,2] [,3] [,4] [,5]
#> [1,]   20   20   20   20   20
#> [2,]   14   14   20   14   20
#> [3,]   20   20   20   20   20
```

## After

``` r
# Replications cut off by max_time. Takes around 20 seconds to run.
library(SimDesign)
setwd(tempdir())

# 1. SimSolve(): the recorded replications should equal those evaluated
solved <- suppressWarnings(SimSolve(
    createDesign(N = NA),
    b = 0.8,
    interval = c(10, 100),
    generate = function(condition, fixed_objects) rnorm(condition$N, 0.5),
    analyse = function(condition, dat, fixed_objects) {
        Sys.sleep(0.02)
        data.frame(p = t.test(dat)$p.value)
    },
    summarise = function(condition, results, fixed_objects) {
        mean(results$p < 0.05)
    },
    integer = TRUE,
    maxiter = 18,
    verbose = FALSE,
    control = list(max_time = 0.4)
))
root <- attr(solved, 'roots')[[1]]
c(
    recorded = root$total.replications,
    evaluated = sum(!is.na(unlist(root$stored_results)))
)
#>  recorded evaluated 
#>       334       334

Design <- createDesign(N = c(10, 20, 30))
Generate <- function(condition, fixed_objects) condition$N
Summarise <- function(condition, results, fixed_objects) {
    c(mean = mean(results$m))
}

# 2. The timeout should not be listed as a simulation error, and the simulation
#    should stop after 3 seconds rather than redraw the second replication
res <- suppressWarnings(runSimulation(
    Design[1, ],
    replications = 5,
    generate = Generate,
    analyse = function(condition, dat, fixed_objects) {
        start <- proc.time()[3]
        while (proc.time()[3] - start < 2) {
            sqrt(2)
        }
        c(m = dat)
    },
    summarise = Summarise,
    verbose = FALSE,
    save = FALSE,
    control = list(max_time = 3)
))
as.data.frame(res)[, intersect(
    c('N', 'REPLICATIONS', 'ERRORS', 'SIM_TIME'),
    names(res)
)]
#>    N REPLICATIONS SIM_TIME
#> 1 10            1    3.042

# 3. Resuming should bring every row to 20 replications. Repeated, as this
#    depended on where in the replication the timeout landed
run <- function(...) {
    runSimulation(
        Design,
        replications = 20,
        generate = Generate,
        analyse = function(condition, dat, fixed_objects) {
            Sys.sleep(0.02)
            c(m = dat)
        },
        summarise = Summarise,
        verbose = FALSE,
        seed = 1:3,
        filename = 'sim',
        ...
    )
}
sapply(1:5, function(i) {
    suppressWarnings(run(control = list(max_time = 0.7)))
    run()$REPLICATIONS
})
#>      [,1] [,2] [,3] [,4] [,5]
#> [1,]   20   20   20   20   20
#> [2,]   20   20   20   20   20
#> [3,]   20   20   20   20   20
```
