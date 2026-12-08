# Small finitized probabilities must be computed accurately, not set to 0. The symbolic pmf is a
# sum of large terms of alternating sign; it is evaluated with increasing precision until the
# result is stable to double precision. Earlier versions set every probability below about
# 1.4e-14 to 0, so log = TRUE returned -Inf for them.

## Finitized logarithmic pmf for n = 10, computed independently with 300-digit arithmetic
## (mpmath) from the Maclaurin coefficients of the NTSD base function.
log10_exact <- list(
    "1e-4" = c(0.999949999166625, 4.9997499958331252e-5, 3.3331666638887503e-9,
               2.4998749979165629e-13, 1.9998999983332504e-17, 1.6665833319443754e-21,
               1.4284999988094647e-25, 1.2499374989582541e-29, 1.1110555547671912e-33,
               9.9994954051761127e-38, 9.0996258249167565e-42),
    "1e-8" = c(0.99999999499999999, 4.9999999750000001e-9, 3.3333333166666668e-17,
               2.4999999875000001e-25, 1.9999999900000002e-33, 1.6666666583333335e-41,
               1.4285714214285716e-49, 1.2499999937500002e-57, 1.1111111055555557e-65,
               9.999999949999956e-74, 9.0909099621212601e-82))

test_that("small logarithmic probabilities have full relative accuracy", {
    for (th in names(log10_exact)) {
        d <- dlog(10, as.numeric(th))$prob
        expect_true(all(d > 0), info = th)
        expect_equal(d / log10_exact[[th]], rep(1, 11), tolerance = 1e-12, info = th)
    }
})

test_that("small Poisson probabilities match the closed form of the finitized pmf", {
    # g_n(k) = lambda^k / k! * sum_{j=0}^{n-k} (-lambda)^j / j!  (no cancellation for small lambda)
    n <- 10
    for (lambda in c(1e-3, 1e-6)) {
        exact <- vapply(0:n, function(k) lambda^k / factorial(k) *
                            sum((-lambda)^(0:(n - k)) / factorial(0:(n - k))), numeric(1))
        d <- dpois(n, lambda)$prob
        expect_equal(d / exact, rep(1, n + 1), tolerance = 1e-12, info = paste("lambda =", lambda))
    }
})

test_that("log = TRUE gives finite log-probabilities for small parameters", {
    expect_true(all(is.finite(dlog(10, 1e-4, log = TRUE)$prob)))
    expect_true(all(is.finite(dpois(10, 1e-3, log = TRUE)$prob)))
    expect_true(all(is.finite(dbinom(10, 1e-3, 20, log = TRUE)$prob)))
    expect_true(all(is.finite(dnegbinom(10, 1e-3, 3, log = TRUE)$prob)))
})

test_that("an exactly zero probability is still returned as 0", {
    # for the finitized Poisson distribution with lambda = 1, P(X = n - 1) = 0 exactly
    expect_identical(dpois(5, 1)$prob[5], 0)
})

test_that("the MFPS upper bound of every family is accepted by its density function", {
    for (n in 1:12) {
        expect_silent(dpois(n, getPoissonMFPS(n)[2]))
        expect_silent(dlog(n, getLogarithmicMFPS(n)[2]))
        for (N in c(10, 25)) if (n <= N) expect_silent(dbinom(n, getBinomialMFPS(n, N)[2], N))
        for (k in c(1, 2, 5)) expect_silent(dnegbinom(n, getNegativeBinomialMFPS(n, k)[2], k))
    }
})
