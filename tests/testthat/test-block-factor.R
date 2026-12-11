# Block factor of the alias sampler: options(finitization.block) changes only the speed.

test_that("the draws are identical for every block factor", {
    old <- options(finitization.block = NULL)
    on.exit(options(old))
    cases <- list(
        function() rpois(3L, 0.1, 1003L),
        function() rpois(9L, 0.8, 37L),
        function() rbinom(4L, 0.1, 10L, 515L),
        function() rnegbinom(3L, 0.1, 4L, 1L),
        function() rlog(3L, 0.2, 2049L)
    )
    for (f in cases) {
        set.seed(11); ref <- f()
        for (b in c(1, 2, 4, 8, 16, 32)) {
            options(finitization.block = b)
            set.seed(11)
            expect_identical(f(), ref)
        }
        options(finitization.block = NULL)
    }
})

test_that("the default block factor is 16 and integer or double values are accepted", {
    old <- options(finitization.block = NULL)
    on.exit(options(old))
    set.seed(3); a <- rpois(3L, 0.1, 100L)
    options(finitization.block = 16L); set.seed(3); b <- rpois(3L, 0.1, 100L)
    options(finitization.block = 8);   set.seed(3); d <- rpois(3L, 0.1, 100L)
    expect_identical(a, b)
    expect_identical(a, d)
})

test_that("invalid block factors are rejected", {
    old <- options(finitization.block = NULL)
    on.exit(options(old))
    for (b in list(3, 64, 0, "16", c(8, 16))) {
        options(finitization.block = b)
        expect_error(rpois(3L, 0.1, 10L), "finitization.block")
    }
})

test_that("tuneBlockFactor() reports a valid block factor and restores the option", {
    old <- options(finitization.block = 4)
    on.exit(options(old))
    res <- suppressMessages(tuneBlockFactor(draws = 2000, reps = 2, blocks = c(4, 16)))
    expect_s3_class(res, "data.frame")
    expect_identical(res$block, c(4, 16))
    expect_true(attr(res, "best") %in% c(4, 16))
    expect_equal(min(res$relative), 1)
    expect_identical(getOption("finitization.block"), 4)
    suppressMessages(tuneBlockFactor(draws = 2000, reps = 1, blocks = 8, set = TRUE))
    expect_identical(getOption("finitization.block"), 8)
    expect_error(tuneBlockFactor(blocks = 3), "subset")
    expect_error(tuneBlockFactor(set = NA), "TRUE or FALSE")
})
