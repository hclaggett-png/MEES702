# Fast Function
# add description here of the function and what it does

.stmt_end <- function(src, start) {
    depth <- 0; seen <- FALSE
    for (i in start:length(src)) {
        chars  <- strsplit(src[i], "")[[1]]
        opens  <- sum(chars %in% c("(", "{"))
        closes <- sum(chars %in% c(")", "}"))
        depth  <- depth + opens - closes
        if (opens + closes > 0) seen <- TRUE
        if (seen && depth <= 0) return(i)
    }
    stop("Could not find the end of the statement starting at line ", start)
}

# Build a fixed copy of funtimes::notrend_test
.build_notrend <- function(lm_closed_form = TRUE, batch_ar = FALSE) {
    src <- deparse(funtimes::notrend_test)

    # Optimization 2
    if (batch_ar) {
        sample_line <- grep("e <- sample\\(Z, size = n, replace = TRUE\\)", src)[1]
        if (is.na(sample_line)) stop("Anchor for the AR bootstrap loop was not found.")
        for_lines  <- grep("^\\s*for \\(", src[seq_len(sample_line)])
        loop_start <- max(for_lines)
        loop_end   <- .stmt_end(src, loop_start)

        batch_code <- c(
            "        burn <- 100  # burn-in so the AR process reaches stationarity",
            "        E <- matrix(sample(Z, size = (n + burn) * B, replace = TRUE),",
            "                    nrow = n + burn, ncol = B)",
            "        if (length(pheta) > 0) {",
            "            Yf <- stats::filter(E, filter = pheta, method = 'recursive')",
            "            Y  <- matrix(as.numeric(Yf), nrow = n + burn)[(burn + 1):(n + burn), , drop = FALSE]",
            "        } else {",
            "            Y  <- E[(burn + 1):(n + burn), , drop = FALSE]",
            "        }"
        )
        src <- c(src[seq_len(loop_start - 1)], batch_code,
                 if (loop_end < length(src)) src[(loop_end + 1):length(src)])
    }

    # Optimization 1
    if (lm_closed_form) {
        k <- grep("boot.stat <- sapply.*summary\\(lm", src)[1]
        if (is.na(k)) stop("Anchor for the lm bootstrap statistic was not found.")
        k_end <- .stmt_end(src, k)

        fast_lm <- c(
            "        boot.stat <- {",
            "            n    <- nrow(Y)",
            "            tc   <- t - mean(t)                         # centered time index",
            "            Sxx  <- sum(tc^2)",
            "            beta <- drop(crossprod(tc, Y)) / Sxx        # OLS slope, all columns",
            "            sst  <- colSums(Y^2) - n * colMeans(Y)^2    # total sum of squares",
            "            sse  <- sst - beta^2 * Sxx                  # residual sum of squares",
            "            beta / sqrt(sse / (n - 2) / Sxx)            # slope t-statistics",
            "        }"
        )
        src <- c(src[seq_len(k - 1)], fast_lm,
                 if (k_end < length(src)) src[(k_end + 1):length(src)])
    }

    fn <- eval(parse(text = paste(src, collapse = "\n")))
    environment(fn) <- asNamespace("funtimes")   # internal helpers still resolve
    fn
}

# Intermediate version
notrend_v1 <- .build_notrend(lm_closed_form = TRUE, batch_ar = FALSE)

# Final core
.notrend_core <- .build_notrend(lm_closed_form = TRUE, batch_ar = TRUE)

# Final version and validation checking
notrend_fast <- function(x, B = 1000, ...) {
    if (!is.numeric(x))
        stop("'x' must be a numeric vector or time series.", call. = FALSE)
    if (anyNA(x))
        stop("'x' contains NA values; remove or impute them first.", call. = FALSE)
    if (length(x) < 10)
        stop("'x' is too short (need at least 10 observations).", call. = FALSE)
    if (stats::var(x) == 0)
        stop("'x' is constant; the test is undefined.", call. = FALSE)
    if (!is.numeric(B) || length(B) != 1 || is.na(B) || B < 1)
        stop("'B' must be a single positive number.", call. = FALSE)
    .notrend_core(x, B = B, ...)
}