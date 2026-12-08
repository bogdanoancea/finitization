#' The density for the Logarithmic distribution.
#'
#' \code{dlog(n, theta, val, log)} computes the finitized Logarithmic density for each value in \code{val}.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param theta The parameter of the finitized Logarithmic distribution.
#' @param val A vector with the values of the variable for which the probability density is computed.
#'            If \code{NULL}, a data frame containing all possible values, i.e. \code{0 ... n}, and the corresponding
#'            probabilities is returned.
#' @param log Logical; if TRUE, the (natural) logarithm of the computed probabilities is returned.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A \code{data.frame} object with two columns: \code{val} containing the values and
#'         \code{prob} containing the corresponding densities (or their logarithms if \code{log = TRUE}).
#'
#' @examples
#' library(finitization)
#' dlog(4, 0.1, c(0,1,3))
#' dlog(4, 0.1, c(0,1,3), log = TRUE)
#'
#' @include utils.R
#' @export
dlog <- function(n, theta, val = NULL, log = FALSE, check_mfps = TRUE) {
    fname <- "dlog"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Logarithmic", fname, open = TRUE)
    checkFlag(log, "log", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Logarithmic", n, list("theta" = theta), fname)
    finDensity(spec, val, log, check_mfps)
}

#' Maximum feasible parameter space for the finitized Logarithmic distribution.
#'
#' \code{getLogarithmicMFPS(n)} computes and returns the maximum feasible parameter space for the finitized Logarithmic distribution.
#'
#' @param n The finitization order. It should be an integer > 0.
#'
#' @return A vector with two elements where the first element is the lower limit and the second is the upper limit.
#'   The lower limit is always 0 (the MFPS is \eqn{(0, \theta_{max}]}, since \eqn{\theta = 0} itself is excluded).
#'
#' @examples
#' library(finitization)
#' getLogarithmicMFPS(1)
#'
#' @include utils.R
#' @export
getLogarithmicMFPS <- function(n) {
    fname <- "getLogarithmicMFPS"
    if (missing(n)) stopMissing("n", fname)
    checkIntegerValue(n, "n", fname)
    cachedMFPS(paste("log", n, sep = ":"), function() {
        fg <- function(theta) {
            "x"
        }
        body(fg)[[2]] <- parse(text = MFPS_pdf(n, NULL, getLogarithmicType()))[[1]]
        bounds <- findSolutions(fg)
        # The lower bound is 0 for every n: as theta -> 0 each finitized probability behaves
        # like theta^x / (x + 1) > 0. Evaluated in double precision, pdf(n - 1) suffers
        # catastrophic cancellation for small theta, and its round-off noise crosses zero
        # many times, which made findSolutions() report spurious positive lower bounds for
        # n >= 4 (e.g. 0.000179 for n = 4). Only the upper bound is taken from the root search.
        c(0, bounds[2L])
    })
}

#' The string representation of the probability density function for the finitized Logarithmic distribution.
#'
#' \code{printFinitizedLogarithmicDensity(n, val, latex)} computes and prints the string representation of the pdf.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param val The value for which the pdf is printed. If \code{NULL}, the pdf for all values (0 ... n) is printed.
#' @param latex Logical; if TRUE the output is formatted in LaTeX.
#'
#' @return A character vector containing the string representation(s) of the pdf.
#'
#' @examples
#' library(finitization)
#' printFinitizedLogarithmicDensity(4)
#'
#' @include utils.R
#' @export
printFinitizedLogarithmicDensity <- function(n, val = NULL, latex = FALSE) {
    fname <- "printFinitizedLogarithmicDensity"
    if (missing(n)) stopMissing("n", fname)
    checkIntegerValue(n, "n", fname)
    if (!is.null(val))
        checkVals(n, val, fname)
    checkFlag(latex, "latex", fname)
    r <- printDensity(n, val, NULL, getLogarithmicType(), latex)
    invisible(r)
}

#' Random values generation for the finitized Logarithmic distribution.
#'
#' \code{rlog(n, theta, no)} generates random values according to the finitized Logarithmic distribution.
#'
#' @param n The finitization order. It should be an integer > 1.
#' @param theta The parameter of the Logarithmic distribution.
#' @param no The number of random values to be generated.
#' @param check_mfps Logical; if \code{TRUE} (default), stop with an informative error (reporting the MFPS
#'   bounds) when the parameter lies outside the maximum feasible parameter space (MFPS), where some finitized
#'   probabilities are negative. If \code{FALSE}, negative probabilities are set to 0 and the remaining ones
#'   renormalized before sampling, with a warning; the draws then do not follow the finitized distribution.
#'
#' @return A vector of integers containing random values generated from the finitized Logarithmic distribution.
#'
#' @examples
#' library(finitization)
#' rlog(2, 0.25, 10)
#'
#' @include utils.R
#' @export
rlog <- function(n, theta, no, check_mfps = TRUE) {
    fname <- "rlog"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    if (missing(no)) stopMissing("no", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Logarithmic", fname, open = TRUE)
    checkIntegerValue(no, "no", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Logarithmic", n, list("theta" = theta), fname)
    finRandom(spec, no, check_mfps)
}

#' The cumulative distribution function (CDF) for the finitized Logarithmic distribution.
#'
#' \code{plog(n, theta, val, log.p, lower.tail)} computes the CDF for the finitized Logarithmic distribution at specified value(s).
#'
#' @param n The finitization order. A positive integer (> 0).
#' @param theta The parameter of the finitized Logarithmic distribution.
#' @param val A numeric vector of values at which to compute the CDF.
#'            If \code{NULL} (default), the function returns the full CDF over all values from \code{0} to \code{n}.
#' @param log.p Logical; if \code{TRUE}, returns cumulative probabilities on the log scale.
#' @param lower.tail Logical; if \code{TRUE} (default), probabilities are computed as \eqn{P(X \le x)};
#'                   if \code{FALSE}, as \eqn{P(X > x)}.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return
#' A \code{data.frame} with the following columns:
#' \describe{
#'   \item{\code{val}}{The input values (either the user-supplied \code{val} or \code{0:n}).}
#'   \item{\code{cdf}}{The corresponding cumulative probabilities (or log-probabilities if \code{log.p = TRUE}).}
#' }
#'
#' @examples
#' library(finitization)
#' # Evaluate CDF at specific points
#' plog(4, 0.1, val = c(0, 2, 4))
#'
#' # Full CDF from 0 to 4
#' plog(4, 0.1)
#'
#' # Upper-tail probabilities
#' plog(4, 0.1, val = c(0, 2, 4), lower.tail = FALSE)
#'
#' # Log-scale CDF
#' plog(4, 0.1, log.p = TRUE)
#'
#' @include utils.R
#' @export
plog <- function(n, theta, val = NULL, log.p = FALSE, lower.tail = TRUE, check_mfps = TRUE) {
    fname <- "plog"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Logarithmic", fname, open = TRUE)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Logarithmic", n, list("theta" = theta), fname)
    finCDF(spec, val, lower.tail, log.p, check_mfps)
}

#' The quantile function for the finitized Logarithmic distribution.
#'
#' \code{qlog(n, theta, p, lower.tail, log.p)} computes the quantile function for the finitized Logarithmic distribution.
#'
#' @param n The finitization order. An integer > 0.
#' @param theta The parameter of the finitized Logarithmic distribution.
#' @param p A numeric vector of probabilities. For \code{lower.tail = TRUE} (default), these are interpreted as \eqn{P(X \le x)};
#'          if \code{lower.tail = FALSE} they are interpreted as \eqn{P(X > x)}.
#' @param lower.tail Logical; if TRUE (default) the input probabilities are lower-tail probabilities, otherwise upper-tail probabilities.
#' @param log.p Logical; if TRUE, the probabilities in \code{p} are assumed to be given on the logarithmic scale.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A numeric vector of quantiles corresponding to the input probabilities.
#'
#' @examples
#' library(finitization)
#' qlog(4, 0.1, p = c(0.1, 0.1, 0.9))
#' qlog(4, 0.1, p = c(0.1, 0.1, 0.9), lower.tail = FALSE)
#'
#' @include utils.R
#' @export
qlog <- function(n, theta, p, lower.tail = TRUE, log.p = FALSE, check_mfps = TRUE) {
    fname <- "qlog"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    if (missing(p)) stopMissing("p", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Logarithmic", fname, open = TRUE)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Logarithmic", n, list("theta" = theta), fname)
    finQuantile(spec, p, lower.tail, log.p, check_mfps, pname = "p")
}

