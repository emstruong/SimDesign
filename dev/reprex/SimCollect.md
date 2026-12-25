# SimCollect() mixing design rows

Output of [`SimCollect.R`](SimCollect.R).

## Before

``` r
# SimCollect() with files that each contain more than one design row
library(SimDesign)
setwd(tempdir())

Design <- createDesign(N = c(10, 20))
run <- function(filename, replications) {
    invisible(runSimulation(
        Design,
        replications = replications,
        # every replication returns its own N, so results can be traced
        generate = function(condition, fixed_objects) condition$N,
        analyse = function(condition, dat, fixed_objects) c(m = dat),
        summarise = function(condition, results, fixed_objects) {
            c(mean = mean(results$m), n_results = nrow(results))
        },
        verbose = FALSE,
        save = FALSE,
        filename = filename
    ))
}
cols <- c('N', 'mean', 'n_results', 'REPLICATIONS')

run('file1', 5)
run('file2', 5)
run('file3', c(5, 2)) # as when max_time is reached in the second row

# 1. The means should be 10 and 20
SimCollect(files = c('file1.rds', 'file2.rds'))[, cols]
#> # A tibble: 2 x 4
#>       N  mean n_results REPLICATIONS
#>   <dbl> <dbl>     <dbl>        <dbl>
#> 1    10    15        10           10
#> 2    20    15        10           10

# 2. Unequal replications: should give 10 and 7 replications
SimCollect(files = c('file1.rds', 'file3.rds'))[, cols]
#> Error in `SimCollect()`:
#> ! all(sapply(readin, function(x) length(unique(x$REPLICATIONS)) ==  .... is not TRUE
```

## After

``` r
# SimCollect() with files that each contain more than one design row
library(SimDesign)
setwd(tempdir())

Design <- createDesign(N = c(10, 20))
run <- function(filename, replications) {
    invisible(runSimulation(
        Design,
        replications = replications,
        # every replication returns its own N, so results can be traced
        generate = function(condition, fixed_objects) condition$N,
        analyse = function(condition, dat, fixed_objects) c(m = dat),
        summarise = function(condition, results, fixed_objects) {
            c(mean = mean(results$m), n_results = nrow(results))
        },
        verbose = FALSE,
        save = FALSE,
        filename = filename
    ))
}
cols <- c('N', 'mean', 'n_results', 'REPLICATIONS')

run('file1', 5)
run('file2', 5)
run('file3', c(5, 2)) # as when max_time is reached in the second row

# 1. The means should be 10 and 20
SimCollect(files = c('file1.rds', 'file2.rds'))[, cols]
#> # A tibble: 2 x 4
#>       N  mean n_results REPLICATIONS
#>   <dbl> <dbl>     <dbl>        <dbl>
#> 1    10    10        10           10
#> 2    20    20        10           10

# 2. Unequal replications: should give 10 and 7 replications
SimCollect(files = c('file1.rds', 'file3.rds'))[, cols]
#> Warning in SimCollect(files = c("file1.rds", "file3.rds")): Simulation results
#> do not contain the same number of REPLICATIONS
#> # A tibble: 2 x 4
#>       N  mean n_results REPLICATIONS
#>   <dbl> <dbl>     <dbl>        <dbl>
#> 1    10    10        10           10
#> 2    20    20         7            7
```
