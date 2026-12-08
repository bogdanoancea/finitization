#' The density for the finitized Poisson distribution.
#'
#' \code{dpois(n, theta, val, log)} computes the finitized Poisson density for each value in \code{val}.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param theta The parameter of the finitized Poisson distribution.
#' @param val A vector with the values of the variable for which the probability density is computed.
#'            If \code{NULL}, a data frame containing all possible values (0, 1, ..., n)
#'            and the corresponding probabilities is returned.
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
#' dpois(4, 0.5, c(0,1,3))
#' dpois(4, 0.5, c(0,1,3), log = TRUE)
#'
#' @include utils.R
#' @export
dpois <- function(n, theta, val = NULL, log = FALSE, check_mfps = TRUE) {
    fname <- "dpois"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Poisson", fname, open = FALSE)
    checkFlag(log, "log", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Poisson", n, list("theta" = theta), fname)
    finDensity(spec, val, log, check_mfps)
}

#' The string representation of the probability density function for the finitized Poisson distribution.
#'
#' \code{printFinitizedPoissonDensity(n, val, latex)} computes and prints the string
#' representation of the probability density function for the finitized Poisson distribution.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param val The value of the variable for which the probability density function is printed. If NULL, this function computes the
#' string representation of the pdf for all possible values, i.e. \code{{0 .. n}}.
#' @param latex If TRUE, a string representation of the pdf formatted in Latex format is printed, otherwise this function prints
#' the string representation of the pdf as an R expression.
#' @return This function silently returns a vector of type \code{\link[base]{character}} with the string representation of the pdf(s).
#' The length of the vector is the same with the length of the parameter \code{val}, i.e. one element for each value in \code{val}.
#'
#' @examples
#' library(finitization)
#' printFinitizedPoissonDensity(4)
#'
#' @include utils.R
#' @export
printFinitizedPoissonDensity <- function(n, val = NULL, latex = FALSE) {
    fname <- "printFinitizedPoissonDensity"
    if (missing(n)) stopMissing("n", fname)
    checkIntegerValue(n, "n", fname)
    if (!is.null(val))
        checkVals(n, val, fname)
    checkFlag(latex, "latex", fname)
    r <- printDensity(n, val, NULL, getPoissonType(), latex)
    invisible(r)
}

#' Maximum feasible parameter space  for the finitized Poisson distribution.
#'
#' \code{getPoissonMFPS(n)} computes and returns the maximum feasible parameter space for the finitized Poisson distribution.
#'
#' @param  n The finitization order. It should be an integer > 0.
#' @return A vector with two elements where the first element is the lower limit of the maximum feasible parameter space
#' and the second is the upper limit.
#'
#' @examples
#' library(finitization)
#' getPoissonMFPS(4)
#'
#' @include utils.R
#' @export
getPoissonMFPS <- function(n) {
    fname <- "getPoissonMFPS"
    if (missing(n)) stopMissing("n", fname)
    checkIntegerValue(n, "n", fname)
    cachedMFPS(paste("pois", n, sep = ":"), function() {
        fg <- function(theta) {
            "x"
        }
        body(fg)[[2]] <- parse(text = MFPS_pdf(n, NULL, getPoissonType()))[[1]]
        feasibleBounds(findSolutions(fg), n, list(), "theta", getPoissonType())
    })
}

#' Random values generation  for the finitized Poisson distribution.
#'
#' \code{rpois(n, theta, no)} generates random values according to the finitized Poisson distribution with parameter \code{theta}.
#'
#' @param n The finitization order. It should be an integer > 1.
#' @param theta The parameter of the Poisson distribution.
#' @param no The number of random values to be generated.
#' @param check_mfps Logical; if \code{TRUE} (default), stop with an informative error (reporting the MFPS
#'   bounds) when the parameter lies outside the maximum feasible parameter space (MFPS), where some finitized
#'   probabilities are negative. If \code{FALSE}, negative probabilities are set to 0 and the remaining ones
#'   renormalized before sampling, with a warning; the draws then do not follow the finitized distribution.
#'
#' @return \code{rpois} returns a vector of type \code{\link[base]{integer}} containing random values generated according to the finitized Poisson distribution.
#' The number of values is given by the parameter \code{no}.
#'
#' @examples
#' library(finitization)
#' rpois(2, 0.5, 10)
#'
#' @include utils.R
#' @export
rpois <- function(n, theta, no, check_mfps = TRUE) {
    fname <- "rpois"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    if (missing(no)) stopMissing("no", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Poisson", fname, open = FALSE)
    checkIntegerValue(no, "no", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Poisson", n, list("theta" = theta), fname)
    finRandom(spec, no, check_mfps)
}

#' The cumulative distribution function (CDF) for the finitized Poisson distribution.
#'
#' \code{ppois(n, theta, val, log.p, lower.tail)} computes the CDF for the finitized Poisson distribution at specified value(s).
#'
#' @param n The finitization order. A positive integer (> 0).
#' @param theta The mean parameter of the finitized Poisson distribution.
#' @param val A numeric vector of values at which to compute the CDF.
#'            If \code{NULL} (default), the function returns the full CDF over the entire support (0, 1, ..., n).
#' @param log.p Logical; if \code{TRUE}, returns cumulative probabilities on the log scale.
#' @param lower.tail Logical; if \code{TRUE} (default), probabilities are calculated as \eqn{P(X \le x)}.
#'                   If \code{FALSE}, returns upper-tail probabilities \eqn{P(X > x)}.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return
#' A \code{data.frame} with columns:
#' \describe{
#'   \item{\code{val}}{The evaluated values (input \code{val} or the full range \code{0:n}).}
#'   \item{\code{cdf}}{The corresponding cumulative probabilities (or log-probabilities if \code{log.p = TRUE}).}
#' }
#'
#' @examples
#' # Compute CDF at specific values
#' ppois(n = 4, theta = 0.5, val = c(0, 2, 4))
#'
#' # Compute full CDF over range 0 to 4
#' ppois(n = 4, theta = 0.5)
#'
#' # Upper-tail probabilities
#' ppois(n = 4, theta = 0.5, val = c(0, 2, 4), lower.tail = FALSE)
#'
#' # Log-scale cumulative probabilities
#' ppois(n = 4, theta = 0.5, log.p = TRUE)
#'
#' @include utils.R
#' @export
ppois <- function(n, theta, val = NULL, log.p = FALSE, lower.tail = TRUE, check_mfps = TRUE) {
    fname <- "ppois"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Poisson", fname, open = FALSE)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Poisson", n, list("theta" = theta), fname)
    finCDF(spec, val, lower.tail, log.p, check_mfps)
}

#' The quantile function for the finitized Poisson distribution.
#'
#' \code{qpois(n, theta, p, lower.tail, log.p)} computes the quantile(s) corresponding to the given probability(ies)
#' for the finitized Poisson distribution.
#'
#' @param n The finitization order. An integer > 0.
#' @param theta The parameter of the finitized Poisson distribution.
#' @param p A numeric vector of probabilities. For \code{lower.tail = TRUE} (default), these are interpreted as \eqn{P(X \le x)};
#'          if \code{lower.tail = FALSE} they are interpreted as \eqn{P(X > x)}.
#' @param lower.tail Logical; if TRUE (default) the input probabilities are lower-tail probabilities; otherwise, they are upper-tail.
#' @param log.p Logical; if TRUE the probabilities in \code{p} are assumed to be on the logarithmic scale.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A numeric vector of quantiles corresponding to the input probabilities. Each quantile is defined as the
#'         smallest integer \eqn{x} for which the cumulative probability is at least the given probability.
#'
#' @examples
#' # For a finitized Poisson distribution with n = 4 and theta = 0.5:
#' qpois(n = 4, theta = 0.5, p = c(0.1, 0.5, 0.9))
#' qpois(n = 4, theta = 0.5, p = c(0.1, 0.5, 0.9), lower.tail = FALSE)
#'
#' @include utils.R
#' @export
qpois <- function(n, theta, p, lower.tail = TRUE, log.p = FALSE, check_mfps = TRUE) {
    fname <- "qpois"
    if (missing(n)) stopMissing("n", fname)
    if (missing(theta)) stopMissing("theta", fname)
    if (missing(p)) stopMissing("p", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(theta, "theta", "Poisson", fname, open = FALSE)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Poisson", n, list("theta" = theta), fname)
    finQuantile(spec, p, lower.tail, log.p, check_mfps, pname = "p")
}

