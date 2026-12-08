# Tests for the runtime check of the maximum feasible parameter space (MFPS),
# the removal of the clamping of negative probabilities in the C++ code,
# and the error handling of invalid input.

# ---------------------------------------------------------------------------
# 1. Negative finitized probabilities are no longer set to 0 in the C++ code
# ---------------------------------------------------------------------------

test_that("negative finitized probabilities are returned, not clamped to 0", {
    # theta = 0.4 is outside the MFPS of the finitized Logarithmic distribution with n = 5.
    # Reference values computed independently with 80-digit decimal arithmetic.
    expected <- c(0.776470418, 0.193671804, -0.043401614, 0.113111496, -0.058134253, 0.018282142)
    expect_warning(d <- dlog(5, 0.4, check_mfps = FALSE), "outside the maximum feasible parameter space")
    expect_equal(d$prob, expected, tolerance = 1e-7)
    expect_true(any(d$prob < 0))
    # The finitized probabilities always sum to 1, even outside the MFPS
    # (version 0.1.0 returned a sum of 1.10 here because the negative values were set to 0).
    expect_equal(sum(d$prob), 1, tolerance = 1e-12)
})

test_that("c_d returns negative values for parameters outside the MFPS in every family", {
    expect_true(any(c_d(5, 0:5, list(theta = 0.4), getLogarithmicType()) < 0))
    expect_true(any(c_d(4, 0:4, list(p = 0.5, N = 10), getBinomialType()) < 0))
    expect_true(any(c_d(4, 0:4, list(q = 0.5, k = 3), getNegativeBinomialType()) < 0))
})

test_that("round-off-sized values are still mapped to exactly 0", {
    # For tiny theta the high-order probabilities are below double precision and must not
    # show up as spurious negative values.
    d <- dlog(8, 0.001)
    expect_true(all(d$prob >= 0))
})

# ---------------------------------------------------------------------------
# 2. The check is on by default and stops with an informative error
# ---------------------------------------------------------------------------

test_that("d/p/q/r stop with an informative MFPS error by default (Logarithmic)", {
    msg <- "outside the maximum feasible parameter space \\(MFPS\\)"
    expect_error(dlog(5, 0.4), msg)
    expect_error(plog(5, 0.4), msg)
    expect_error(qlog(5, 0.4, p = 0.5), msg)
    expect_error(rlog(5, 0.4, 10), msg)
})

test_that("d/p/q/r stop with an informative MFPS error by default (Binomial)", {
    msg <- "outside the maximum feasible parameter space \\(MFPS\\)"
    expect_error(dbinom(4, 0.5, 10), msg)
    expect_error(pbinom(4, 0.5, 10), msg)
    expect_error(qbinom(4, 0.5, 10, prob = 0.5), msg)
    expect_error(rbinom(4, 0.5, 10, 10), msg)
})

test_that("d/p/q/r stop with an informative MFPS error by default (Negative Binomial)", {
    msg <- "outside the maximum feasible parameter space \\(MFPS\\)"
    expect_error(dnegbinom(4, 0.5, 3), msg)
    expect_error(pnegbinom(4, 0.5, 3), msg)
    expect_error(qnegbinom(4, 0.5, 3, p = 0.5), msg)
    expect_error(rnegbinom(4, 0.5, 3, 10), msg)
})

test_that("the error message names the parameter, the failing probability, the bounds and the opt-out", {
    err <- tryCatch(dbinom(4, 0.5, 10), error = function(e) conditionMessage(e))
    expect_match(err, "^dbinom\\(\\): p = 0.5 is outside", perl = TRUE)
    expect_match(err, "Binomial distribution with n = 4 and N = 10", fixed = TRUE)
    expect_match(err, "P(X = ", fixed = TRUE)
    expect_match(err, "The MFPS is [0, 0.142857] (see getBinomialMFPS(4, 10))", fixed = TRUE)
    expect_match(err, "check_mfps = FALSE", fixed = TRUE)

    err <- tryCatch(rnegbinom(4, 0.5, 3, 5), error = function(e) conditionMessage(e))
    expect_match(err, "^rnegbinom\\(\\): q = 0.5", perl = TRUE)
    expect_match(err, "getNegativeBinomialMFPS(4, 3)", fixed = TRUE)
})

test_that("the check uses the full support even when only some values are requested", {
    # P(X = 2) and P(X = 4) are negative, but P(X = 0) is fine: the call must still fail.
    expect_error(dlog(5, 0.4, val = 0), "MFPS")
    expect_error(plog(5, 0.4, val = 0), "MFPS")
})

# ---------------------------------------------------------------------------
# 3. check_mfps = FALSE turns the check off
# ---------------------------------------------------------------------------

test_that("check_mfps = FALSE computes the values and only warns", {
    w <- "outside the maximum feasible parameter space"
    expect_warning(d <- dbinom(4, 0.5, 10, check_mfps = FALSE), w)
    expect_s3_class(d, "data.frame")
    expect_equal(nrow(d), 5)

    expect_warning(p <- pnegbinom(4, 0.5, 3, check_mfps = FALSE), w)
    expect_equal(p$cdf, cumsum(c_d(4, 0:4, list(q = 0.5, k = 3), getNegativeBinomialType())))

    expect_warning(q <- qlog(5, 0.4, p = c(0.5, 0.99), check_mfps = FALSE), w)
    expect_length(q, 2)
})

test_that("rXXX with check_mfps = FALSE samples from the clamped pmf with a warning", {
    set.seed(1)
    expect_warning(x <- rlog(5, 0.4, 2000, check_mfps = FALSE), "set to 0 before sampling")
    expect_length(x, 2000)
    # Values whose finitized probability is negative (2 and 4) are never drawn.
    expect_false(any(x %in% c(2, 4)))
})

test_that("for parameters inside the MFPS, check_mfps does not change the results", {
    expect_identical(dpois(4, 0.5), dpois(4, 0.5, check_mfps = FALSE))
    expect_identical(plog(4, 0.1), plog(4, 0.1, check_mfps = FALSE))
    expect_identical(qbinom(4, 0.1, 4, prob = c(0.1, 0.5, 0.9)),
                     qbinom(4, 0.1, 4, prob = c(0.1, 0.5, 0.9), check_mfps = FALSE))
    set.seed(42); a <- rnegbinom(4, 0.1, 3, 100)
    set.seed(42); b <- rnegbinom(4, 0.1, 3, 100, check_mfps = FALSE)
    expect_identical(a, b)
})

test_that("valid parameters give neither errors nor warnings", {
    expect_silent(dpois(4, 0.5))
    expect_silent(ppois(4, 1))
    expect_silent(dlog(4, 0.1))
    expect_silent(dbinom(4, 0.1, 10))
    expect_silent(dnegbinom(4, 0.1, 3))
    expect_silent(rpois(4, 0.5, 10))
    expect_silent(rbinom(4, 0.14, 10, 10))
})

# ---------------------------------------------------------------------------
# 4. The check agrees with the MFPS bounds returned by get<Family>MFPS()
# ---------------------------------------------------------------------------

test_that("the check switches exactly at the upper MFPS bound (Logarithmic, n = 5)", {
    # Exact (80-digit) values: P(X = 4) = 9.966e-08 at 0.1943 and -2.752e-06 at 0.195.
    ul <- getLogarithmicMFPS(5)[2]
    expect_true(ul > 0.1943 && ul < 0.195)
    expect_silent(dlog(5, 0.1943))
    expect_error(dlog(5, 0.195), "MFPS")
})

test_that("the check agrees with getBinomialMFPS() and getNegativeBinomialMFPS() on a grid", {
    ub <- getBinomialMFPS(4, 10)[2]
    for (p in seq(0.001, ub * (1 - 1e-3), length.out = 8))
        expect_silent(dbinom(4, p, 10))
    for (p in c(ub * (1 + 1e-3), 0.2, 0.5, 0.9))
        expect_error(dbinom(4, p, 10), "MFPS", info = paste("p =", p))

    uq <- getNegativeBinomialMFPS(4, 3)[2]
    for (q in seq(0.001, uq * (1 - 1e-3), length.out = 8))
        expect_silent(dnegbinom(4, q, 3))
    for (q in c(uq * (1 + 1e-3), 0.3, 0.6))
        expect_error(dnegbinom(4, q, 3), "MFPS", info = paste("q =", q))
})

test_that("the check agrees with getPoissonMFPS() on a grid", {
    expect_equal(getPoissonMFPS(5), c(0, 1))
    for (theta in seq(0, 1, by = 0.125))
        expect_silent(dpois(5, theta))
})

test_that("getLogarithmicMFPS() returns a lower bound of 0 for every n", {
    # Double-precision round-off used to give spurious lower bounds for n >= 4
    # (e.g. 0.000179 for n = 4); 60-digit evaluation shows the pmf is positive down to 0.
    for (n in 2:8)
        expect_equal(getLogarithmicMFPS(n)[1], 0, info = paste("n =", n))
})

test_that("small Logarithmic theta values are not rejected by round-off noise", {
    # Before the pmf was evaluated with 60 digits, about 15% of these values produced
    # spurious negative probabilities and therefore false MFPS errors.
    for (n in 4:8) {
        for (theta in 10^seq(-6, -2, length.out = 40)) {
            d <- dlog(n, theta)
            expect_true(all(d$prob >= 0), info = paste("n =", n, "theta =", theta))
        }
    }
    expect_silent(dlog(4, 0.0001))
    expect_silent(dlog(4, 0.00012))
    # Reference values from an independent 60-digit evaluation (theta = 0.00012, n = 4).
    expect_equal(dlog(4, 0.00012)$prob[1:4], c(9.999400e-01, 5.999640e-05, 4.799712e-09, 4.319740e-13),
                 tolerance = 1e-6)
})

# ---------------------------------------------------------------------------
# 5. MFPS bounds are cached
# ---------------------------------------------------------------------------

test_that("MFPS bounds are cached per family and shape parameters", {
    clearMFPSCache()
    expect_length(ls(envir = .mfpsCache), 0)
    b1 <- getBinomialMFPS(3, 7)
    expect_true(exists("binom:3:7", envir = .mfpsCache, inherits = FALSE))
    expect_identical(getBinomialMFPS(3, 7), b1)
    getNegativeBinomialMFPS(3, 7)
    expect_true(exists("negbinom:3:7", envir = .mfpsCache, inherits = FALSE))
    # The MFPS error also fills the cache (the bounds are only computed on that path).
    clearMFPSCache()
    expect_error(dbinom(4, 0.5, 10), "MFPS")
    expect_true(exists("binom:4:10", envir = .mfpsCache, inherits = FALSE))
    # Valid calls do not compute the bounds at all.
    clearMFPSCache()
    dbinom(4, 0.1, 10)
    expect_length(ls(envir = .mfpsCache), 0)
})

# ---------------------------------------------------------------------------
# 6. Invalid input stops with an error instead of returning NULL
# ---------------------------------------------------------------------------

test_that("a vector parameter gives a clear error instead of crashing", {
    expect_error(dpois(4, c(0.1, 0.2)), "must be a single number, not a vector of length 2")
    expect_error(dlog(4, c(0.1, 0.2)), "must be a single number")
    expect_error(ppois(4, c(0.1, 0.2)), "must be a single number")
    expect_error(qlog(4, c(0.1, 0.2), p = 0.5), "must be a single number")
    expect_error(rpois(4, c(0.1, 0.2), 5), "must be a single number")
    expect_error(dbinom(4, c(0.1, 0.2), 4), "must be a single number")
    expect_error(dnegbinom(4, c(0.1, 0.2), 4), "must be a single number")
})

test_that("parameters of the wrong type or outside [0, 1] give errors", {
    expect_error(dpois(4, "a"), "must be a single number")
    expect_error(dpois(4, NA_real_), "must be a single number")
    expect_error(dpois(4, 1.5), "must be in \\[0, 1\\]")
    expect_error(dbinom(4, -0.1, 4), "must be in \\[0, 1\\]")
    expect_error(dnegbinom(4, 2, 4), "must be in \\[0, 1\\]")
    # The Logarithmic distribution is only defined for 0 < theta < 1.
    expect_error(dlog(4, 0), "must be in \\(0, 1\\)")
    expect_error(dlog(4, 1), "must be in \\(0, 1\\)")
})

test_that("invalid n, N, k, no and val give errors", {
    expect_error(dpois(2.5, 0.3), "'n' must be an integer >= 0")
    expect_error(dpois(-1, 0.3), "'n' must be an integer >= 0")
    expect_error(dpois(c(2, 3), 0.3), "'n' must be a single integer")
    expect_error(dbinom(4, 0.1, 4.5), "'N' must be an integer")
    expect_error(dnegbinom(4, 0.1, "a"), "'k' must be a single integer")
    expect_error(rpois(4, 0.5, -1), "'no' must be an integer >= 0")
    expect_error(dpois(4, 0.5, val = c(0, 5)), "'val' must be")
    expect_error(dpois(4, 0.5, val = TRUE), "'val' must be")
    expect_error(dpois(4, 0.5, val = NA), "'val' must be")
})

test_that("missing arguments give errors", {
    expect_error(dpois(4), "argument 'theta' is missing")
    expect_error(dbinom(4, 0.5), "argument 'N' is missing")
    expect_error(rlog(4, 0.1), "argument 'no' is missing")
    expect_error(qpois(4, 0.5), "argument 'p' is missing")
    expect_error(getNegativeBinomialMFPS(4), "argument 'k' is missing")
})

test_that("invalid logical flags give errors", {
    expect_error(dpois(4, 0.5, check_mfps = NA), "'check_mfps' must be TRUE or FALSE")
    expect_error(dpois(4, 0.5, check_mfps = "yes"), "'check_mfps' must be TRUE or FALSE")
    expect_error(ppois(4, 0.5, lower.tail = NA), "'lower.tail' must be TRUE or FALSE")
    expect_error(dpois(4, 0.5, log = 1), "'log' must be TRUE or FALSE")
})
