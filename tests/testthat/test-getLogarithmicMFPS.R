
test_that("getLogarithmicMFPS returns a numeric vector of length 2 and lower < upper for valid n", {
    result <- getLogarithmicMFPS(2)

    # Check result is numeric, length 2, and lower < upper.
    # Check that the result is numeric and has exactly two elements.
    expect_type(result, "double")
    expect_length(result, 2)

    # Check that the lower limit is less than the upper limit.
    expect_true(result[1] < result[2], info = paste("Lower bound", result[1], "is not less than upper bound", result[2]))
})

test_that("getLogarithmicMFPS returns expected values for n = 2", {
    # For n = 2, the expected MFPS (rounded to 7 decimals) is [0.0000000, 0.4404231].
    expected <- c(0.0000000, 0.4404231)
    res <- getLogarithmicMFPS(2)
    expect_equal(round(res, 7), expected, info = paste("Expected:", toString(expected), "| Got:", toString(round(res, 7))))
})

test_that("getLogarithmicMFPS returns expected values for n = 3", {
    # For n = 3, the expected MFPS is [0.0000000, 0.3115801] (rounded to 7 decimals).
    expected <- c(0.0000000, 0.3115801)
    res <- getLogarithmicMFPS(3)
    expect_equal(round(res, 7), expected, info = paste("Expected:", toString(expected), "| Got:", toString(round(res, 7))))
})

test_that("getLogarithmicMFPS returns expected values for n = 4", {
    # For n = 4, the expected MFPS is (0, 0.2397019] (rounded to 7 decimals).
    expected <- c(0, 0.2397019)
    res <- getLogarithmicMFPS(4)
    expect_equal(round(res, 7), expected, info = paste("Expected:", toString(expected), "| Got:", toString(round(res, 7))))
})

test_that("getLogarithmicMFPS returns expected truncated values for n = 7", {
    # For n = 7, we check by scaling the output by 1e3 and truncating,
    # expecting the result to equal c(0, 140).
    expected = c(0, 140)
    res <- getLogarithmicMFPS(7)
    expect_equal(trunc(res * 1e3), expected, info = paste("Expected:", toString(expected), "| Got:", toString(trunc(res * 1e3))))
})

test_that("getLogarithmicMFPS stops with an error for non-integer n", {
    # Providing a non-integer for n should trigger an input validation.
    expect_error(getLogarithmicMFPS(2.5), "must be an integer")
})

test_that("getLogarithmicMFPS stops with an error when n is missing", {
    # When n is not provided, the function should stop with an error.
    expect_error(getLogarithmicMFPS(), "is missing", info = "Expected an error when 'n' is missing")
})


test_that("getLogarithmicMFPS stops with an error when non-integer values are provided", {
    inputs <- c(2.5, 4.5)
    for (args in inputs) {
        expect_error(do.call(getLogarithmicMFPS, as.list(args)), "must be an integer",
                    info = paste("Expected an error for non-integer input:", toString(args)))
    }
    # Passing a non-integer for n should trigger input validation.
})


test_that("parameters within MFPS produce valid logarithmic samples", {
    n  <- 5
    no <- 1000

    mfps  <- getLogarithmicMFPS(n)
    theta <- 0.19

    # User responsibility: verify theta is within MFPS before sampling
    expect_true(theta >= mfps[1] && theta <= mfps[2])

    # Should successfully generate samples
    result <- rlog(n, theta, no)

    expect_equal(length(result), no)
    expect_true(all(result >= 0))
    expect_true(all(result <= n))
})

## Exact upper bounds, computed independently with 60-digit arithmetic (mpmath) as the root
## of h_n(r) = (n+1)[-log(1+r) - sum_{m=1}^n (-r)^m/m] + (-r)^n/n, r = theta/(1-theta),
## which is a nonzero multiple of pdf(n - 1). The earlier double-precision root search of
## the symbolic pdf(n - 1) was off by up to 1.9e-6 (n = 10) and overestimated the bound
## for n = 6, 9 and 10.
log_mfps_exact <- c(
    "1"  = 0.71533186295916153832, "2"  = 0.44042308774538205993,
    "3"  = 0.31158011245370224805, "4"  = 0.23970189795717605090,
    "5"  = 0.19432490375614091638, "6"  = 0.16320992795590987251,
    "7"  = 0.14059652100030305767, "8"  = 0.12344093704727768421,
    "9"  = 0.10999060897599661099, "10" = 0.099167704530867847124,
    "11" = 0.090273980909971898123, "12" = 0.082837685144922273634,
    "13" = 0.076528846286664404879, "14" = 0.071109857443475059942,
    "15" = 0.066405340130140599240, "20" = 0.049886385682925954072,
    "30" = 0.033298613273719151114)

test_that("getLogarithmicMFPS upper bounds agree with the exact values to near machine precision", {
    for (n in as.integer(names(log_mfps_exact))) {
        ul <- getLogarithmicMFPS(n)[2]
        expect_equal(ul, log_mfps_exact[[as.character(n)]], tolerance = 1e-13,
                     info = paste("n =", n))
    }
})

test_that("the upper bound returned by getLogarithmicMFPS is itself inside the MFPS", {
    for (n in c(1:15, 20, 30)) {
        ul <- getLogarithmicMFPS(n)[2]
        d <- dlog(n, ul)$prob
        expect_true(all(d >= 0 & d <= 1), info = paste("n =", n))
    }
    # Just above the bound the pmf is no longer a probability distribution: P(X = n - 1) is
    # negative, and small probabilities are computed accurately, so even a relative step of
    # 1e-12 is detected.
    for (n in c(1:15, 20, 30)) {
        ul <- getLogarithmicMFPS(n)[2]
        expect_error(dlog(n, ul * (1 + 1e-12)), "outside the maximum feasible parameter space",
                     info = paste("n =", n))
    }
})

test_that("the logarithmic upper bound lies in (1/(n+1), 1) and decreases with n", {
    ul <- vapply(1:30, function(n) getLogarithmicMFPS(n)[2], numeric(1))
    expect_true(all(ul > 1 / (2:31) & ul < 1))
    expect_true(all(diff(ul) < 0))
})

test_that("for n = 0 the logarithmic MFPS is the whole parameter space", {
    expect_equal(getLogarithmicMFPS(0), c(0, 1))
})
