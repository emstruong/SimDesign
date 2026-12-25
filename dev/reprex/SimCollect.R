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

# 2. Unequal replications: should give 10 and 7 replications
SimCollect(files = c('file1.rds', 'file3.rds'))[, cols]
