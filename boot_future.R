install.packages(c("foreach", "doParallel", "doRNG", "future", "furrr"))
set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)
workers <- 2L

boot_mean_future <- function(x, n_boot = 1000, workers = 2L, seed = 702) {
    old_plan <- future::plan("list")
    on.exit(future::plan(old_plan), add = TRUE)
    future::plan(future::multisession, workers = workers)

    furrr::future_map_dbl(
        seq_len(n_boot),
        function(i) {
            n <- length(x)
            mean(x[sample.int(n, n, replace = TRUE)])
        },
        .options = furrr::furrr_options(seed = seed)
    )
}

boot_means7 = boot_mean_future(oysters)
identical(boot_means7, boot_means6)

boot_means8 = boot_mean_future(oysters)
identical(boot_means7, boot_means8)

boot_means9 = boot_mean_future(oysters, workers = 10)
identical(boot_means7, boot_means9)