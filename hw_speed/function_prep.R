# HW 2 MEES 702

# Loading packages
library(profvis)
library(bench)
library(funtimes)

# BASELINE PROFILING ----
# Setting up function
notrend_orig <- funtimes::notrend_test

# Creating heavy example dataset
set.seed(1)
x <- as.numeric(arima.sim(list(ar = 0.5), n = 500))

# Setting up for line-level profiling
writeLines(c("notrend_prof <-", deparse(funtimes::notrend_test)),
           "profile.R")
source("profile.R", keep.source = TRUE)
environment(notrend_prof) <- asNamespace("funtimes")

# Loading fast function
source("fast_function.R")

# Flame graph
set.seed(123)
p <- profvis(notrend_prof(x, B = 2000), interval = 0.01)
print(p)
# Saving image for report of original function flame graph
htmlwidgets::saveWidget(p, "flame_original.html")

# Creating summary of the profiling outputs
set.seed(123)
Rprof("prof.out", memory.profiling = TRUE, line.profiling = TRUE)
invisible(notrend_prof(x, B = 2000))
Rprof(NULL)
tab <- summaryRprof("prof.out", memory = "both", lines = "show")

# Show most time consuming operations
head(tab$by.self, 10)
head(tab$by.total, 15)
print(head(tab$by.line, 10)) # Showing top source lines

# EQUIVALENCES ----

set.seed(123); res_orig <- notrend_orig(x, B = 2000)
set.seed(123); res_v1   <- notrend_v1(x, B = 2000)
stopifnot(isTRUE(all.equal(res_origp.value,  resv1p.value)),
          isTRUE(all.equal(res_origstatistic,resv1statistic)))
cat("v1 matches original exactly.\n")

# Final version
set.seed(123); res_fast <- notrend_fast(x, B = 2000)
stopifnot(isTRUE(all.equal(res_origstatistic,resfaststatistic)))
cat("Observed statistic: original =", res_orig$statistic,
    "| fast =", res_fast$statistic, "\n")

set.seed(42); p_orig <- replicate(40, notrend_orig(x, B = 500)$p.value)
set.seed(42); p_fast <- replicate(40, notrend_fast(x, B = 500)$p.value)
print(rbind(original = summary(p_orig), fast = summary(p_fast)))
print(ks.test(p_orig, p_fast))
cat("Mean |p_orig - p_fast| =", abs(mean(p_orig) - mean(p_fast)),
    "(should be within Monte Carlo error)\n")
# DEFENSIVE EDGE TESTING ----
safe_run <- function(f, ...) {
    warns <- character()
    out <- tryCatch(
        withCallingHandlers(
            { f(...); "OK" },
            warning = function(w) {
                warns <<- c(warns, conditionMessage(w))
                invokeRestart("muffleWarning")
            }
        ),
        error = function(e) paste("ERROR:", conditionMessage(e))
    )
    if (length(warns)) out <- paste0(out, " [WARN: ", paste(warns, collapse = "; "), "]")
    substr(out, 1, 90)    # keep the table readable
}

x_na <- replace(x, 10, NA)
cases <- list(
    "NA value in series"    = list(x = x_na),
    "Character input"       = list(x = as.character(x)),
    "Invalid B (negative)"  = list(x = x, B = -5)
)

edge_results <- data.frame(
    case     = names(cases),
    original = sapply(cases, function(a) do.call(safe_run, c(list(notrend_orig), a, list())) ),
    fast     = sapply(cases, function(a) do.call(safe_run, c(list(notrend_fast), a, list())) ),
    row.names = NULL
)
print(edge_results, right = FALSE)


# Running benchmarking
# Original function
set.seed(123)
bm <- bench::mark(
    original = {
        set.seed(123)
        notrend_orig(x, B = 2000)
    },

    version_1 = {
        set.seed(123)
        notrend_v1(x, B = 2000)
    },

    final_version = {
        set.seed(123)
        notrend_fast(x, B = 2000)
    },

    iterations = 5,

    check = FALSE
)

# Extract benchmark results into df
bm_summary <- data.frame(
    expression = as.character(bm$expression),
    median_seconds = as.numeric(bm$median),
    itr_sec = bm$`itr/sec`,
    memory_MB = as.numeric(bm$mem_alloc) / 1024^2
)

# Print results of benchmarking
print(bm_summary)

# Checking for speed improvements
# Extract median runtimes in seconds
times <- as.numeric(bm$median)
cat(sprintf("V1 speedup:    %.1fx\n", times[1] / times[2]))
cat(sprintf("Final speedup: %.1fx\n", times[1] / times[3]))
cat(sprintf("Memory (final vs original): %.2fx\n",
            as.numeric(bmmemalloc[3])/as.numeric(bmmem_alloc[1])))
# Tradeoffs for small inputs
x_small <- x[1:50]
bm_small <- bench::mark(
    original  = { set.seed(1); notrend_orig(x_small, B = 100) },
    version_1 = { set.seed(1); notrend_v1(x_small, B = 100) },
    final     = { set.seed(1); notrend_fast(x_small, B = 100) },
    iterations = 20, check = FALSE
)
print(data.frame(
    version        = as.character(bm_small$expression),
    median_seconds = as.numeric(bm_small$median),
    itr_sec        = bm_small$`itr/sec`,
    mem_alloc_MB   = as.numeric(bm_small$mem_alloc) / 1024^2
))

