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
