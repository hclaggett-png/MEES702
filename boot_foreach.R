# Boot parallel

# We have a sample dataset given to us
set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)

# Set the number of workers
workers <- 2L

install.packages("doRNG")
library(doRNG)
boot_mean_foreach <- function(x, n_boot = 1000, workers = 2L, seed = 702) {
    # Bind the function to the local environment, as
    # foreach(...) doRNG::%dorng% { ... } throws a syntax error
    `%dorng%` <- doRNG::`%dorng%`

    cl <- parallel::makeCluster(workers, type = "PSOCK")
    on.exit({
        tryCatch(parallel::stopCluster(cl), finally = foreach::registerDoSEQ())
    }, add = TRUE)
    doParallel::registerDoParallel(cl)

    foreach::foreach(i = seq_len(n_boot), .combine = c, .export = "x",
                     .noexport = "x", .options.RNG = seed) %dorng% {
                         n <- length(x)
                         mean(x[sample.int(n, n, replace = TRUE)])
                     }
}

boot_means4 = boot_mean_foreach(oysters)
boot_means5 = boot_mean_foreach(oysters)
identical(boot_means4, boot_means5)

boot_means6 = boot_mean_foreach(oysters, workers = 10)
identical(boot_means4, boot_means6)
