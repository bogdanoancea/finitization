#' Choose the block factor of the random variate generator
#'
#' The \code{r} functions (\code{\link{rpois}}, \code{\link{rbinom}},
#' \code{\link{rnegbinom}}, \code{\link{rlog}}) draw from the finitized pmf with
#' the alias method, processing the draws in blocks of \eqn{B}. The block factor
#' is set with \code{options(finitization.block = B)}, where \eqn{B} is one of
#' 1, 2, 4, 8, 16 or 32; the default is 16. It only affects the speed: the draws
#' are the same for every block factor and the same seed. The fastest value
#' depends on the processor and the compiler.
#'
#' \code{tuneBlockFactor()} times the generator for each candidate block factor
#' on the current machine and reports the fastest one. It does not change the
#' option unless \code{set = TRUE}.
#'
#' @param n Finitization order of the finitized Poisson distribution used for
#'   the timing.
#' @param theta Parameter of that distribution.
#' @param draws Number of draws per timed call.
#' @param reps Number of timed calls per block factor; the median is reported.
#' @param blocks Candidate block factors, a subset of \code{c(1, 2, 4, 8, 16, 32)}.
#' @param set If \code{TRUE}, set \code{options(finitization.block)} to the
#'   fastest block factor.
#'
#' @return Invisibly, a data frame with the block factor, the median time in
#'   milliseconds per call and the time relative to the fastest block factor,
#'   with the fastest block factor as attribute \code{"best"}. A summary is
#'   printed.
#'
#' @examples
#' \donttest{
#' tuneBlockFactor(draws = 1e5, reps = 5)
#' }
#' old <- options(finitization.block = 8)
#' x <- rpois(3, 0.1, 10)
#' options(old)
#' @export
tuneBlockFactor <- function(n = 3, theta = 0.1, draws = 1e6, reps = 15,
                            blocks = c(1, 2, 4, 8, 16, 32), set = FALSE) {
    allowed <- c(1, 2, 4, 8, 16, 32)
    if (!is.numeric(blocks) || length(blocks) < 1 || !all(blocks %in% allowed))
        stop("'blocks' must be a subset of c(1, 2, 4, 8, 16, 32).")
    checkFlag(set, "set", "tuneBlockFactor")
    draws <- as.integer(draws)
    reps <- as.integer(reps)
    if (is.na(draws) || draws < 1L) stop("'draws' must be a positive integer.")
    if (is.na(reps) || reps < 1L) stop("'reps' must be a positive integer.")
    pmf <- dpois(n, theta)$prob

    old <- options(finitization.block = getOption("finitization.block"))
    on.exit(options(old))
    blocks <- sort(unique(blocks))
    times <- matrix(NA_real_, reps, length(blocks))
    for (r in seq_len(reps)) {
        for (i in sample(seq_along(blocks))) {
            options(finitization.block = blocks[i])
            t0 <- Sys.time()
            rvalues_pmf(pmf, draws)
            times[r, i] <- as.numeric(Sys.time() - t0, units = "secs") * 1000
        }
    }
    med <- apply(times, 2, stats::median)
    res <- data.frame(block = blocks, median_ms = med, relative = med / min(med))
    best <- blocks[which.min(med)]
    attr(res, "best") <- best
    print(res, digits = 3, row.names = FALSE)
    message(sprintf("Fastest block factor on this machine: %d (current: %s).", best,
                    format(if (is.null(old$finitization.block)) 16 else old$finitization.block)))
    if (set) {
        on.exit()
        options(finitization.block = best)
        message(sprintf("options(finitization.block = %d) set for this session.", best))
    } else {
        message(sprintf("Use options(finitization.block = %d) to use it.", best))
    }
    invisible(res)
}
