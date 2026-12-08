#' The density for the finitized Negative Binomial distribution.
#'
#' \code{dnegbinom(n, q, k, val, log)} computes the finitized Negative Binomial density for \code{val}.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param q The parameter of the finitized Negative Binomial distribution - the success probability for each trial (\eqn{q \in [0,1]}).
#' @param k The number of failures until the experiment is stopped, \code{k > 0}.
#' @param val A vector with the values of the variable for which the probability density is computed. If \code{NULL},
#'            a data frame containing all possible values, i.e. \code{0 ... n}, and the corresponding probabilities is returned.
#' @param log Logical; if TRUE, the (natural) logarithm of the computed densities is returned.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A \code{data.frame} object with two columns: \code{val} containing the values and \code{prob} containing the corresponding densities (or their logarithms if \code{log = TRUE}).
#'
#' @examples
#' library(finitization)
#' dnegbinom(4, 0.12, 4)
#' dnegbinom(4, 0.12, 4, log = TRUE)
#'
#' @include utils.R
#' @export
dnegbinom <- function(n, q, k, val = NULL, log = FALSE, check_mfps = TRUE) {
    fname <- "dnegbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(q)) stopMissing("q", fname)
    if (missing(k)) stopMissing("k", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(q, "q", "Negative Binomial", fname, open = FALSE)
    checkIntegerValue(k, "k", fname)
    checkFlag(log, "log", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("NegativeBinomial", n, list("q" = q, "k" = k), fname)
    finDensity(spec, val, log, check_mfps)
}

#' The quantile function for the finitized Negative Binomial distribution.
#'
#' \code{qnegbinomial(n, q, k, p, lower.tail = TRUE, log.p = FALSE)} computes the quantile(s)
#' corresponding to the given probability(ies) for the finitized Negative Binomial distribution.
#'
#' @param n The finitization order. An integer > 0.
#' @param q The success probability for each trial (\eqn{q \in [0,1]}).
#' @param k The number of failures until the experiment is stopped, \code{k > 0}.
#' @param p A numeric vector of probabilities. For \code{lower.tail = TRUE} (default), these are interpreted
#' as \eqn{P(X \le x)}; if \code{lower.tail = FALSE}, they represent \eqn{P(X > x)}.
#' @param lower.tail Logical; if TRUE (default) the input probabilities are lower-tail probabilities,
#' otherwise they are upper-tail probabilities.
#' @param log.p Logical; if TRUE, the probabilities in \code{p} are assumed to be on the logarithmic scale.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A numeric vector of quantiles corresponding to the input probabilities. Each quantile is the smallest integer
#' for which the cumulative probability is at least the given probability.
#'
#' @examples
#' library(finitization)
#' qnegbinom(n = 4, q = 0.12, k = 4, p = c(0.1, 0.5, 0.9))
#' qnegbinom(n = 4, q = 0.12, k = 4, p = c(0.1, 0.5, 0.9), lower.tail = FALSE)
#'
#' @include utils.R
#' @export
qnegbinom <- function(n, q, k, p, lower.tail = TRUE, log.p = FALSE, check_mfps = TRUE) {
    fname <- "qnegbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(q)) stopMissing("q", fname)
    if (missing(k)) stopMissing("k", fname)
    if (missing(p)) stopMissing("p", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(q, "q", "Negative Binomial", fname, open = FALSE)
    checkIntegerValue(k, "k", fname)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("NegativeBinomial", n, list("q" = q, "k" = k), fname)
    finQuantile(spec, p, lower.tail, log.p, check_mfps, pname = "p")
}

#' Maximum feasible parameter space  for the finitized Negative Binomial distribution.
#'
#' \code{getNegativeBinomialMFPS(n, k)} computes and returns the maximum feasible parameter space for the finitized Negative
#' Binomial distribution with parameter \code{k}.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param k The number of failures until the experiment is stopped,\code{k > 0}.
#' @return A vector with two elements where the first element is the lower limit of the maximum feasible parameter space
#' and the second is the upper limit.
#'
#' @examples
#' library(finitization)
#' getNegativeBinomialMFPS(2, 4)
#'
#' @include utils.R
#' @export
getNegativeBinomialMFPS <- function(n, k) {
    fname <- "getNegativeBinomialMFPS"
    if (missing(n)) stopMissing("n", fname)
    if (missing(k)) stopMissing("k", fname)
    checkIntegerValue(n, "n", fname)
    checkIntegerValue(k, "k", fname)
    cachedMFPS(paste("negbinom", n, k, sep = ":"), function() {
        fg <- function(q) {
            "x"
        }
        body(fg)[[2]] <- parse(text = MFPS_pdf(n, list("k" = k), getNegativeBinomialType()))[[1]]
        feasibleBounds(findSolutions(fg), n, list("k" = k), "q", getNegativeBinomialType())
    })
}

#' The string representation of the probability density function for the finitized Negative Binomial distribution.
#'
#' \code{printFinitizedNegativeBinomialDensity(n,k, val, latex)} computes and prints the string
#' representation of the probability density function for the finitized Negative Binomial distribution with parameter \code{k}.
#'
#' @param n The finitization order. It should be an integer > 0.
#' @param k The number of failures until the experiment is stopped,\code{k > 0}.
#' @param val The value of the variable for which the probability density function is printed. If NULL, this function computes the
#' string representation of the pdf for all possible values, i.e. \code{{0 .. n}}.
#' @param latex If TRUE, a string representation of the pdf formatted in Latex format is printed, otherwise this function prints
#' the string representation of the pdf as an R expression.
#' @return This function silently returns a vector of type \code{\link[base]{character}} with the string representation of the pdf(s).
#' The length of the vector is the same with the length of the parameter \code{val}, i.e. one element for each value in \code{val}.
#'
#' @examples
#' library(finitization)
#' printFinitizedNegativeBinomialDensity(4, 4)
#'
#' @include utils.R
#' @export
printFinitizedNegativeBinomialDensity <- function(n, k, val = NULL, latex = FALSE) {
    fname <- "printFinitizedNegativeBinomialDensity"
    if (missing(n)) stopMissing("n", fname)
    if (missing(k)) stopMissing("k", fname)
    checkIntegerValue(n, "n", fname)
    checkIntegerValue(k, "k", fname)
    if (!is.null(val))
        checkVals(n, val, fname)
    checkFlag(latex, "latex", fname)
    r <- printDensity(n, val, list("k" = k), getNegativeBinomialType(), latex)
    invisible(r)
}

#' Random values generation for the finitized Negative Binomial distribution.
#'
#' \code{rnegbinom(n, q, k, no)} generates random values according to the finitized Binomial distribution with parameters \code{q,k}.
#'
#' @param n The finitization order. It should be an integer > 1.
#' @param q The parameter of the finitized Negative Binomial distribution - the success probability for each trial.\eqn{q \in [0,1]}
#' @param k The number of failures until the experiment is stopped,\code{k > 0}.
#' @param no The number of random values to be generated.
#' @param check_mfps Logical; if \code{TRUE} (default), stop with an informative error (reporting the MFPS
#'   bounds) when the parameter lies outside the maximum feasible parameter space (MFPS), where some finitized
#'   probabilities are negative. If \code{FALSE}, negative probabilities are set to 0 and the remaining ones
#'   renormalized before sampling, with a warning; the draws then do not follow the finitized distribution.
#'
#' @return \code{rpois} returns a vector of type \code{\link[base]{integer}} containing random values generated according to the finitized Negative
#' Binomial distribution. The number of values is given by the parameter \code{no}.
#'
#' @examples
#' library(finitization)
#' rnegbinom(2, 0.15, 2, 10)
#'
#' @include utils.R
#' @export
rnegbinom <- function(n, q, k, no, check_mfps = TRUE) {
    fname <- "rnegbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(q)) stopMissing("q", fname)
    if (missing(k)) stopMissing("k", fname)
    if (missing(no)) stopMissing("no", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(q, "q", "Negative Binomial", fname, open = FALSE)
    checkIntegerValue(k, "k", fname)
    checkIntegerValue(no, "no", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("NegativeBinomial", n, list("q" = q, "k" = k), fname)
    finRandom(spec, no, check_mfps)
}

#' The cumulative distribution function (CDF) for the finitized Negative Binomial distribution.
#'
#' \code{pnegbinom(n, q, k, val, log.p, lower.tail)} computes the CDF for the finitized Negative Binomial distribution at specified value(s).
#'
#' @param n The finitization order. A positive integer (> 0).
#' @param q The success probability for each trial (\eqn{0 \le q \le 1}).
#' @param k The target number of failures before stopping; a positive integer.
#' @param val A numeric vector of values at which to compute the CDF.
#'            If \code{NULL} (default), the function returns the full CDF over all possible outcomes (0, 1, ..., n).
#' @param log.p Logical; if \code{TRUE}, returns cumulative probabilities on the log scale.
#' @param lower.tail Logical; if \code{TRUE} (default), probabilities are computed as \eqn{P(X \le x)};
#'                   if \code{FALSE}, as \eqn{P(X > x)}.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return
#' A \code{data.frame} with two columns:
#' \describe{
#'   \item{\code{val}}{The input values (either specified \code{val} or the full sequence from \code{0} to \code{n}).}
#'   \item{\code{cdf}}{The corresponding cumulative probabilities (or log-probabilities if \code{log.p = TRUE}).}
#' }
#'
#' @examples
#' library(finitization)
#' # Compute CDF at specific values
#' pnegbinom(4, 0.12, 4, val = c(0, 2, 4))
#'
#' # Compute full CDF over range 0 to 4
#' pnegbinom(4, 0.12, 4)
#'
#' # Upper-tail probabilities
#' pnegbinom(4, 0.12, 4, val = c(0, 2, 4), lower.tail = FALSE)
#'
#' # Log-scale cumulative probabilities
#' pnegbinom(4, 0.12, 4, log.p = TRUE)
#'
#' @include utils.R
#' @export
pnegbinom <- function(n, q, k, val = NULL, log.p = FALSE, lower.tail = TRUE, check_mfps = TRUE) {
    fname <- "pnegbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(q)) stopMissing("q", fname)
    if (missing(k)) stopMissing("k", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(q, "q", "Negative Binomial", fname, open = FALSE)
    checkIntegerValue(k, "k", fname)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("NegativeBinomial", n, list("q" = q, "k" = k), fname)
    finCDF(spec, val, lower.tail, log.p, check_mfps)
}

