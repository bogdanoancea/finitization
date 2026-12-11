# Random generation: branchless alias step and cached pmf.

test_that("rvalues_pmf() gives the same draws as rvalues() for the same seed", {
    cases <- list(
        list(n = 3L, params = list(theta = 0.1), type = getPoissonType()),
        list(n = 9L, params = list(theta = 0.8), type = getPoissonType()),
        list(n = 4L, params = list(N = 10L, p = 0.1), type = getBinomialType()),
        list(n = 3L, params = list(k = 4L, q = 0.1), type = getNegativeBinomialType()),
        list(n = 3L, params = list(theta = 0.2), type = getLogarithmicType())
    )
    for (cs in cases) {
        pmf <- c_d(cs$n, seq(0, cs$n), cs$params, cs$type)
        set.seed(42); a <- rvalues(cs$n, cs$params, 10007L, cs$type)
        set.seed(42); b <- rvalues_pmf(pmf, 10007L)
        expect_identical(a, b)
    }
})

test_that("repeated calls (cached pmf) reproduce the first call", {
    clearMFPSCache()
    set.seed(7); a <- rpois(3L, 0.1, 5000L)
    set.seed(7); b <- rpois(3L, 0.1, 5000L)
    expect_identical(a, b)
    set.seed(7); a <- rlog(3L, 0.2, 333L)
    set.seed(7); b <- rlog(3L, 0.2, 333L)
    expect_identical(a, b)
})

test_that("the cache keys distinguish the parameters", {
    clearMFPSCache()
    p1 <- dpois(3L, 0.1)$prob
    p2 <- dpois(3L, 0.1 + 1e-12)$prob
    expect_false(identical(p1, p2))
    expect_identical(dbinom(3L, 0.1, 5L)$prob, c_d(3L, 0:3, list(N = 5L, p = 0.1), getBinomialType()))
    expect_identical(dbinom(3L, 0.1, 6L)$prob, c_d(3L, 0:3, list(N = 6L, p = 0.1), getBinomialType()))
})

test_that("the pmf cache is bounded", {
    clearMFPSCache()
    for (th in seq(0.01, 0.5, length.out = .pmfCacheMax + 5L)) dpois(2L, th)
    expect_lte(length(.pmfCache), .pmfCacheMax)
    clearMFPSCache()
    expect_identical(length(.pmfCache), 0L)
})

test_that("sample frequencies match the pmf (skewed and flat pmfs)", {
    for (cs in list(list(n = 3L, th = 0.1), list(n = 4L, th = 0.9))) {
        pmf <- dpois(cs$n, cs$th)$prob
        set.seed(1); x <- rpois(cs$n, cs$th, 2e5L)
        obs <- tabulate(x + 1L, nbins = cs$n + 1L)
        ok <- pmf * 2e5 >= 5
        expect_gt(suppressWarnings(chisq.test(obs[ok], p = pmf[ok] / sum(pmf[ok]))$p.value), 1e-4)
    }
})

test_that("negative probabilities: error with the check, warning without it", {
    clearMFPSCache()
    expect_error(rbinom(4L, 0.3, 10L, 10L), "MFPS")
    expect_warning(x <- rbinom(4L, 0.3, 10L, 10L, check_mfps = FALSE), "negative")
    expect_length(x, 10L)
    expect_identical(rpois(3L, 0.1, 0L), integer(0))
})
