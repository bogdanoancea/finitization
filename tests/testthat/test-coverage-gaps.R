# Tests for code paths that the other test files did not exercise
# (missing-argument checks, printing the whole support, quantile edge cases,
# and the samplers for support sizes 1, 2, 8 and > 8).

test_that("every exported function reports a missing required argument", {
    calls <- list(
        dpois = list(n = 4, theta = 0.5),
        ppois = list(n = 4, theta = 0.5),
        qpois = list(n = 4, theta = 0.5, p = 0.5),
        rpois = list(n = 4, theta = 0.5, no = 10),
        dbinom = list(n = 4, p = 0.1, N = 10),
        pbinom = list(n = 4, p = 0.1, N = 10),
        qbinom = list(n = 4, p = 0.1, N = 10, prob = 0.5),
        rbinom = list(n = 4, p = 0.1, N = 10, no = 10),
        dnegbinom = list(n = 4, q = 0.1, k = 3),
        pnegbinom = list(n = 4, q = 0.1, k = 3),
        qnegbinom = list(n = 4, q = 0.1, k = 3, p = 0.5),
        rnegbinom = list(n = 4, q = 0.1, k = 3, no = 10),
        dlog = list(n = 4, theta = 0.1),
        plog = list(n = 4, theta = 0.1),
        qlog = list(n = 4, theta = 0.1, p = 0.5),
        rlog = list(n = 4, theta = 0.1, no = 10),
        printFinitizedPoissonDensity = list(n = 2),
        printFinitizedBinomialDensity = list(n = 2, N = 4),
        printFinitizedNegativeBinomialDensity = list(n = 2, k = 2),
        printFinitizedLogarithmicDensity = list(n = 2)
    )
    for (f in names(calls)) {
        args <- calls[[f]]
        for (a in names(args)) {
            expect_error(do.call(f, args[setdiff(names(args), a)]),
                         sprintf("argument '%s' is missing", a), fixed = TRUE,
                         info = paste(f, a))
        }
    }
})

test_that("the print functions print the whole support when val is NULL", {
    expect_output(s <- printFinitizedPoissonDensity(n = 2), "theta")
    expect_length(s, 3)
    expect_output(s <- printFinitizedBinomialDensity(n = 2, N = 4), "p")
    expect_length(s, 3)
    expect_output(s <- printFinitizedNegativeBinomialDensity(n = 2, k = 2), "q")
    expect_length(s, 3)
    expect_output(s <- printFinitizedLogarithmicDensity(n = 2), "theta")
    expect_length(s, 3)
})

test_that("argument errors describe NULL and zero-length values", {
    expect_error(dpois(NULL, 0.5), "not NULL", fixed = TRUE)
    expect_error(dpois(numeric(0), 0.5), "zero-length numeric vector", fixed = TRUE)
})

test_that("quantile functions reject non-numeric probabilities and keep NA", {
    expect_error(qpois(4, 0.5, "a"), "must be numeric", fixed = TRUE)
    expect_error(qbinom(4, 0.1, 10, prob = "a"), "'prob' must be numeric", fixed = TRUE)
    expect_identical(qpois(4, 0.5, c(NA_real_, 0.5)), c(NA_integer_, 0L))
})

## Support sizes K = n + 1 of 1, 2, 8 and 11 cover the degenerate case, both ends
## of the small-support CDF ladder used on macOS, and the general alias sampler
## (which the other tests reach only on Windows and Linux).
chisq_ok <- function(x, n, prob) {
    obs <- tabulate(x + 1L, nbins = n + 1L)
    expd <- prob * length(x)
    # pool the upper tail so that every cell has an expected count of at least 5
    last <- min(which(cumsum(rev(expd)) >= 5)) # number of cells pooled from the top
    cut <- n + 2L - last
    obs <- c(obs[seq_len(cut - 1L)], sum(obs[cut:(n + 1L)]))
    expd <- c(expd[seq_len(cut - 1L)], sum(expd[cut:(n + 1L)]))
    if (length(obs) < 2L) return(TRUE)
    stats::chisq.test(obs, p = expd / sum(expd))$p.value > 1e-6
}

test_that("rpois is degenerate at 0 for n = 0", {
    set.seed(1)
    expect_identical(unique(rpois(n = 0, theta = 0.5, no = 100)), 0L)
})

test_that("samplers reproduce the pmf for support sizes 2, 8 and 11", {
    set.seed(2026)
    no <- 200003L  # not a multiple of 16, so the remainder loop of the alias sampler runs
    for (n in c(1L, 7L, 10L)) {
        expect_true(chisq_ok(rpois(n, 0.6, no), n, dpois(n, 0.6)$prob), info = paste("pois", n))
        expect_true(chisq_ok(rbinom(n, 0.03, 20, no), n, dbinom(n, 0.03, 20)$prob), info = paste("binom", n))
        expect_true(chisq_ok(rnegbinom(n, 0.03, 3, no), n, dnegbinom(n, 0.03, 3)$prob), info = paste("negbinom", n))
        expect_true(chisq_ok(rlog(n, 0.05, no), n, dlog(n, 0.05)$prob), info = paste("log", n))
        x <- rpois(n, 0.6, no)
        expect_true(all(x >= 0L & x <= n))
    }
})
