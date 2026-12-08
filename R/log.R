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
        feasibleBounds(c(0, logMFPSUpper(n)), n, list(), "theta", getLogarithmicType())
    })
}

#' Upper MFPS bound of the finitized Logarithmic distribution.
#'
#' The upper bound is the root of \eqn{pdf(n-1) = 0}. With \eqn{r = \theta/(1-\theta)},
#' \eqn{pdf(n-1)} is a nonzero multiple of
#' \eqn{h_n(r) = (n+1)[-\log(1+r) - \sum_{m=1}^n (-r)^m/m] + (-r)^n/n}, and
#' \eqn{h_n(r) = (-1)^{n+1} r^n [(n+1) r J_n(r) - 1/n]} with
#' \eqn{J_n(r) = \int_0^1 s^n/(1+rs)\,ds}. The function \eqn{r J_n(r)} is strictly
#' increasing, so the bound is the unique solution of \eqn{r J_n(r) = 1/(n(n+1))}.
#' This form has no cancellation, unlike the symbolic pdf(n - 1) evaluated in double
#' precision, whose root search lost about 1e-6 of accuracy at n = 10.
#'
#' The lower bound is 0 for every n: as theta -> 0 each finitized probability behaves
#' like theta^x / (x + 1) > 0.
#'
#' @param n The finitization order, an integer >= 0.
#' @keywords internal
#' @return The upper bound \eqn{\theta_{max}} (1 for n = 0, where the finitized
#'   distribution is degenerate at 0 for every theta).
#' @importFrom stats uniroot
logMFPSUpper <- function(n) {
    if (n == 0) return(1)
    target <- 1 / (n * (n + 1))
    rJ <- function(r) {
        if (r < 0.5) {
            # alternating series r J_n(r) = sum_j (-1)^j r^(j+1) / (n + j + 1), j >= 0;
            # 60 terms give r^61 < 1e-18 for r < 0.5
            j <- 0:59
            sum((-1)^j * r^(j + 1) / (n + j + 1))
        } else {
            # forward recurrence J_k = (1/k - J_(k-1)) / r from J_0 = log(1 + r) / r;
            # errors grow by at most 1/r <= 2 per step
            J <- log1p(r) / r
            for (k in seq_len(n)) J <- (1 / k - J) / r
            r * J
        }
    }
    f <- function(r) rJ(r) - target
    # the root lies at r > 1/n (f(1/n) < 0); double the upper end until f changes sign
    lo <- 1 / n
    hi <- 2 / n
    while (f(hi) <= 0) {
        lo <- hi
        hi <- 2 * hi
    }
    r <- uniroot(f, c(lo, hi), tol = 1e-15, maxiter = 1000L)$root
    r / (1 + r)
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

