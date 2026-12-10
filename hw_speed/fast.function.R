# Fast Function - called notrend_fast()
# This notrend_fast() function is a replacement for funtimes::notrend_test()
# Includes two optimizations
notrend_v1 <- function (x, B = 1000, test = c("t", "MK", "WAVK"), ar.method = "HVK",
                        ar.order = NULL, ic = "BIC", factor.length = c("user.defined",
                                                                       "adaptive.selection"), Window = NULL, q = 3/4, j = c(8:11))
{
    DNAME <- deparse(substitute(x))
    if (NCOL(x) > 1 | !is.numeric(x)) {
        stop("x is not a vector or univariate time series.")
    }
    if (any(is.na(x))) {
        stop("x contains missing values.")
    }
    x <- as.vector(x)
    n <- length(x)
    test <- match.arg(test)
    if (identical(test, "WAVK")) {
        factor.length <- match.arg(factor.length)
        if (is.null(Window)) {
            Window = round(0.1 * n)
        }
        if (NCOL(q) > 1 | !is.numeric(q) | NROW(q) > 1) {
            stop("q is not a scalar.")
        }
        if (q >= 1 | q <= 0) {
            stop("q is out of range from 0 to 1.")
        }
        if (!is.vector(j) | !is.numeric(j)) {
            stop("j is not a numeric vector.")
        }
        if (factor.length == "user.defined") {
            kn <- Window[1]
        }
        else {
            kn <- n * q^j
        }
        kn <- unique(sort(floor(kn)))
        kn <- kn[kn > 2 & kn < n]
        if (length(kn) == 0) {
            stop("set a proper window.")
        }
        if (factor.length == "adaptive.selection" & length(kn) <
            3) {
            stop("number of possible windows is not enough for adaptive selection. Change parameters 'q' and/or 'j'.")
        }
    }
    B <- round(B)
    if (B <= 0) {
        stop("number of bootstrap samples B must be positive.")
    }
    if (!is.null(ar.order) & (NCOL(ar.order) > 1 | !is.numeric(ar.order) |
                              NROW(ar.order) > 1)) {
        stop("ar.order is not a scalar.")
    }
    if (!is.null(ar.order) && ar.order < 0) {
        stop("ar.order must be non-negative.")
    }
    Y <- array(data = NA, c(n, B))
    t <- c(1:n)/n
    pheta <- ARest(x, ar.order = ar.order, ar.method = ar.method,
                   ic = ic)
    if (length(pheta) > 0) {
        names(pheta) <- paste(rep("phi_", length(pheta)), c(1:length(pheta)),
                              sep = "")
        tmp <- stats::filter(x, pheta, sides = 1)
        Z <- x[(length(pheta) + 1):n] - tmp[length(pheta):(n -
                                                               1)]
        for (i in 1:B) {
            e <- sample(Z, size = n, replace = TRUE)
            Y[, i] <- arima.sim(list(order = c(length(pheta),
                                               0, 0), ar = pheta), n = n, innov = e)
        }
    }
    else {
        Z <- x
        for (i in 1:B) {
            Y[, i] <- sample(Z, size = n, replace = TRUE)
        }
    }
    Z <- na.omit(Z) - mean(Z)
    ESTIMATE <- list(length(pheta), pheta)
    names(ESTIMATE) <- c("AR_order", "AR_coefficients")
    if (test == "t") {
        METHOD <- "Sieve-bootstrap Student's t-test for a linear trend"
        ALTERNATIVE <- "linear trend."
        STATISTIC <- summary(lm(x ~ t))$coefficients["t", "t value"]
        names(STATISTIC) <- "Student's t value"

        # ---- OPTIMIZATION 1: closed-form OLS slope t-statistics ----
        # (replaces sapply(..., summary(lm(Y[, i] ~ t))) over all B columns)
        tc   <- t - mean(t)                          # centered time index
        Sxx  <- sum(tc^2)
        beta <- drop(crossprod(tc, Y)) / Sxx         # OLS slope, all columns
        sst  <- colSums(Y^2) - n * colMeans(Y)^2     # total sum of squares
        sse  <- sst - beta^2 * Sxx                   # residual sum of squares
        boot.stat <- beta / sqrt(sse / (n - 2) / Sxx)
        # -------------------------------------------------------------
    }
    if (test == "MK") {
        METHOD <- "Sieve-bootstrap Mann--Kendall's trend test"
        ALTERNATIVE <- "monotonic trend."
        STATISTIC <- mann_kendall_tau(x)
        names(STATISTIC) <- "Mann--Kendall's tau"
        boot.stat <- sapply(1:dim(Y)[2], function(i) mann_kendall_tau(Y[,
                                                                        i]))
    }
    if (test == "WAVK") {
        METHOD <- "Sieve-bootstrap WAVK trend test"
        ALTERNATIVE <- "(non-)monotonic trend."
        if (length(kn) < 3) {
            kn_opt <- kn[1]
            boot.stat <- sapply(1:dim(Y)[2], function(j) WAVK(Y[,
                                                                j], kn_opt)$Tns)
        }
        else {
            s <- array(data = NA, c(length(kn), B))
            for (i in 1:length(kn)) {
                s[i, ] <- sapply(1:dim(Y)[2], function(j) WAVK(Y[,
                                                                 j], kn[i])$Tns)
            }
            s <- t(apply(s, 1, sort))
            distance <- sapply(1:(length(kn) - 1), function(x) dist(s[x:(x +
                                                                             1), ]))
            argmin <- which.min(distance)
            kn_opt <- kn[argmin]
            boot.stat <- s[argmin, ]
        }
        STATISTIC <- WAVK(x, kn_opt)$Tns
        names(STATISTIC) <- "WAVK test statistic"
        PARAMETER <- kn_opt
        names(PARAMETER) <- "moving window"
    }
    P.VALUE <- mean(abs(boot.stat) >= abs(STATISTIC))
    if (test == "WAVK") {
        structure(list(method = METHOD, data.name = DNAME, statistic = STATISTIC,
                       p.value = P.VALUE, alternative = ALTERNATIVE, estimate = ESTIMATE,
                       parameter = PARAMETER), class = "htest")
    }
    else {
        structure(list(method = METHOD, data.name = DNAME, statistic = STATISTIC,
                       p.value = P.VALUE, alternative = ALTERNATIVE, estimate = ESTIMATE),
                  class = "htest")
    }
}

# ---------------------------------------------------------------------------
# FINAL VERSION: Optimizations 1 + 2
# ---------------------------------------------------------------------------
notrend_fast <- function (x, B = 1000, test = c("t", "MK", "WAVK"), ar.method = "HVK",
                          ar.order = NULL, ic = "BIC", factor.length = c("user.defined",
                                                                         "adaptive.selection"), Window = NULL, q = 3/4, j = c(8:11))
{
    DNAME <- deparse(substitute(x))
    if (NCOL(x) > 1 | !is.numeric(x)) {
        stop("x is not a vector or univariate time series.")
    }
    if (any(is.na(x))) {
        stop("x contains missing values.")
    }
    x <- as.vector(x)
    n <- length(x)
    test <- match.arg(test)
    if (identical(test, "WAVK")) {
        factor.length <- match.arg(factor.length)
        if (is.null(Window)) {
            Window = round(0.1 * n)
        }
        if (NCOL(q) > 1 | !is.numeric(q) | NROW(q) > 1) {
            stop("q is not a scalar.")
        }
        if (q >= 1 | q <= 0) {
            stop("q is out of range from 0 to 1.")
        }
        if (!is.vector(j) | !is.numeric(j)) {
            stop("j is not a numeric vector.")
        }
        if (factor.length == "user.defined") {
            kn <- Window[1]
        }
        else {
            kn <- n * q^j
        }
        kn <- unique(sort(floor(kn)))
        kn <- kn[kn > 2 & kn < n]
        if (length(kn) == 0) {
            stop("set a proper window.")
        }
        if (factor.length == "adaptive.selection" & length(kn) <
            3) {
            stop("number of possible windows is not enough for adaptive selection. Change parameters 'q' and/or 'j'.")
        }
    }
    B <- round(B)
    if (B <= 0) {
        stop("number of bootstrap samples B must be positive.")
    }
    if (!is.null(ar.order) & (NCOL(ar.order) > 1 | !is.numeric(ar.order) |
                              NROW(ar.order) > 1)) {
        stop("ar.order is not a scalar.")
    }
    if (!is.null(ar.order) && ar.order < 0) {
        stop("ar.order must be non-negative.")
    }
    Y <- array(data = NA, c(n, B))
    t <- c(1:n)/n
    pheta <- ARest(x, ar.order = ar.order, ar.method = ar.method,
                   ic = ic)
    if (length(pheta) > 0) {
        names(pheta) <- paste(rep("phi_", length(pheta)), c(1:length(pheta)),
                              sep = "")
        tmp <- stats::filter(x, pheta, sides = 1)
        Z <- x[(length(pheta) + 1):n] - tmp[length(pheta):(n -
                                                               1)]

        # ---- OPTIMIZATION 2: generate all AR bootstrap series at once ----
        # (replaces the for-loop calling sample() + arima.sim() B times)
        burn <- 100  # burn-in so the AR process reaches stationarity
        E <- matrix(sample(Z, size = (n + burn) * B, replace = TRUE),
                    nrow = n + burn, ncol = B)
        Yf <- stats::filter(E, filter = pheta, method = "recursive")
        Y  <- matrix(as.numeric(Yf), nrow = n + burn)[(burn + 1):(n + burn), , drop = FALSE]
        # -------------------------------------------------------------------
    }
    else {
        Z <- x
        for (i in 1:B) {
            Y[, i] <- sample(Z, size = n, replace = TRUE)
        }
    }
    Z <- na.omit(Z) - mean(Z)
    ESTIMATE <- list(length(pheta), pheta)
    names(ESTIMATE) <- c("AR_order", "AR_coefficients")
    if (test == "t") {
        METHOD <- "Sieve-bootstrap Student's t-test for a linear trend"
        ALTERNATIVE <- "linear trend."
        STATISTIC <- summary(lm(x ~ t))$coefficients["t", "t value"]
        names(STATISTIC) <- "Student's t value"

        # ---- OPTIMIZATION 1: closed-form OLS slope t-statistics ----
        # (replaces sapply(..., summary(lm(Y[, i] ~ t))) over all B columns)
        tc   <- t - mean(t)                          # centered time index
        Sxx  <- sum(tc^2)
        beta <- drop(crossprod(tc, Y)) / Sxx         # OLS slope, all columns
        sst  <- colSums(Y^2) - n * colMeans(Y)^2     # total sum of squares
        sse  <- sst - beta^2 * Sxx                   # residual sum of squares
        boot.stat <- beta / sqrt(sse / (n - 2) / Sxx)
        # -------------------------------------------------------------
    }
    if (test == "MK") {
        METHOD <- "Sieve-bootstrap Mann--Kendall's trend test"
        ALTERNATIVE <- "monotonic trend."
        STATISTIC <- mann_kendall_tau(x)
        names(STATISTIC) <- "Mann--Kendall's tau"
        boot.stat <- sapply(1:dim(Y)[2], function(i) mann_kendall_tau(Y[,
                                                                        i]))
    }
    if (test == "WAVK") {
        METHOD <- "Sieve-bootstrap WAVK trend test"
        ALTERNATIVE <- "(non-)monotonic trend."
        if (length(kn) < 3) {
            kn_opt <- kn[1]
            boot.stat <- sapply(1:dim(Y)[2], function(j) WAVK(Y[,
                                                                j], kn_opt)$Tns)
        }
        else {
            s <- array(data = NA, c(length(kn), B))
            for (i in 1:length(kn)) {
                s[i, ] <- sapply(1:dim(Y)[2], function(j) WAVK(Y[,
                                                                 j], kn[i])$Tns)
            }
            s <- t(apply(s, 1, sort))
            distance <- sapply(1:(length(kn) - 1), function(x) dist(s[x:(x +
                                                                             1), ]))
            argmin <- which.min(distance)
            kn_opt <- kn[argmin]
            boot.stat <- s[argmin, ]
        }
        STATISTIC <- WAVK(x, kn_opt)$Tns
        names(STATISTIC) <- "WAVK test statistic"
        PARAMETER <- kn_opt
        names(PARAMETER) <- "moving window"
    }
    P.VALUE <- mean(abs(boot.stat) >= abs(STATISTIC))
    if (test == "WAVK") {
        structure(list(method = METHOD, data.name = DNAME, statistic = STATISTIC,
                       p.value = P.VALUE, alternative = ALTERNATIVE, estimate = ESTIMATE,
                       parameter = PARAMETER), class = "htest")
    }
    else {
        structure(list(method = METHOD, data.name = DNAME, statistic = STATISTIC,
                       p.value = P.VALUE, alternative = ALTERNATIVE, estimate = ESTIMATE),
                  class = "htest")
    }
}

# Both functions call funtimes internals (ARest, mann_kendall_tau, WAVK),
# so set their environment to the package namespace so those resolve.
environment(notrend_v1)   <- asNamespace("funtimes")
environment(notrend_fast) <- asNamespace("funtimes")