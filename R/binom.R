#' The density for the finitized Binomial distribution.
#'
#' \code{dbinom(n, p, N, val, log)} computes the finitized Binomial density for each value in \code{val}.
#'
#' @param n The finitization order. An integer > 0.
#' @param p The success probability for each trial (must satisfy 0 <= p <= 1).
#' @param N The number of trials.
#' @param val A vector of values at which the density is computed. If \code{NULL},
#'            a data frame containing all possible values (from 0 to n) and the corresponding densities is returned.
#' @param log Logical; if TRUE, the (natural) logarithm of the probabilities is returned.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A \code{data.frame} with two columns: \code{val}, which contains the values, and \code{prob},
#'         which contains the corresponding density (or log density if \code{log = TRUE}).
#'
#' @examples
#' library(finitization)
#' dbinom(4, 0.5, 4)
#' dbinom(4, 0.5, 4, log = TRUE)
#'
#' @include utils.R
#' @export
dbinom <- function(n, p, N, val = NULL, log = FALSE, check_mfps = TRUE) {
    fname <- "dbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(p)) stopMissing("p", fname)
    if (missing(N)) stopMissing("N", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(p, "p", "Binomial", fname, open = FALSE)
    checkIntegerValue(N, "N", fname)
    checkFlag(log, "log", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Binomial", n, list("p" = p, "N" = N), fname)
    finDensity(spec, val, log, check_mfps)
}

#' The string representation of the probability density function for the finitized Binomial distribution.
#'
#' \code{printFinitizedBinomialDensity(n, N, val, latex)} computes and prints the string
#' representation of the probability density function for the finitized Binomial distribution.
#'
#' @param n The finitization order. An integer > 0.
#' @param N The number of trials.
#' @param val The value(s) at which the density is printed. If \code{NULL}, prints for all values from 0 to n.
#' @param latex Logical; if TRUE, the output is formatted in LaTeX.
#'
#' @return Silently returns a character vector with the string representation(s) of the pdf.
#'
#' @examples
#' library(finitization)
#' printFinitizedBinomialDensity(4, 4)
#'
#' @include utils.R
#' @export
printFinitizedBinomialDensity <- function(n, N, val = NULL, latex = FALSE) {
    fname <- "printFinitizedBinomialDensity"
    if (missing(n)) stopMissing("n", fname)
    if (missing(N)) stopMissing("N", fname)
    checkIntegerValue(n, "n", fname)
    checkIntegerValue(N, "N", fname)
    if (!is.null(val))
        checkVals(n, val, fname)
    checkFlag(latex, "latex", fname)
    r <- printDensity(n, val, list("N" = N), getBinomialType(), latex)
    invisible(r)
}

#' Maximum feasible parameter space for the finitized Binomial distribution.
#'
#' \code{getBinomialMFPS(n, N)} computes and returns the maximum feasible parameter space for the finitized Binomial distribution.
#'
#' @param n The finitization order. An integer > 0.
#' @param N The number of trials.
#'
#' @return A vector of two elements, where the first element is the lower limit and the second element is the upper limit of the maximum feasible parameter space.
#'
#' @examples
#' library(finitization)
#' getBinomialMFPS(2, 4)
#'
#' @include utils.R
#' @export
getBinomialMFPS <- function(n, N) {
    fname <- "getBinomialMFPS"
    if (missing(n)) stopMissing("n", fname)
    if (missing(N)) stopMissing("N", fname)
    checkIntegerValue(n, "n", fname)
    checkIntegerValue(N, "N", fname)
    cachedMFPS(paste("binom", n, N, sep = ":"), function() {
        fg <- function(p) {
            "x"
        }
        body(fg)[[2]] <- parse(text = MFPS_pdf(n, list("N" = N), getBinomialType()))[[1]]
        feasibleBounds(findSolutions(fg), n, list("N" = N), "p", getBinomialType())
    })
}

#' Random values generation for the finitized Binomial distribution.
#'
#' \code{rbinom(n, p, N, no)} generates random values according to the finitized Binomial distribution.
#'
#' @param n The finitization order. An integer > 1.
#' @param p The success probability for each trial (0 <= p <= 1).
#' @param N The number of trials.
#' @param no The number of random values to be generated.
#' @param check_mfps Logical; if \code{TRUE} (default), stop with an informative error (reporting the MFPS
#'   bounds) when the parameter lies outside the maximum feasible parameter space (MFPS), where some finitized
#'   probabilities are negative. If \code{FALSE}, negative probabilities are set to 0 and the remaining ones
#'   renormalized before sampling, with a warning; the draws then do not follow the finitized distribution.
#'
#' @return An integer vector of length \code{no}, with random values drawn from the finitized Binomial distribution.
#'
#' @examples
#' library(finitization)
#' rbinom(2, 0.5, 2, 10)
#'
#' @include utils.R
#' @export
rbinom <- function(n, p, N, no, check_mfps = TRUE) {
    fname <- "rbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(p)) stopMissing("p", fname)
    if (missing(N)) stopMissing("N", fname)
    if (missing(no)) stopMissing("no", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(p, "p", "Binomial", fname, open = FALSE)
    checkIntegerValue(N, "N", fname)
    checkIntegerValue(no, "no", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Binomial", n, list("p" = p, "N" = N), fname)
    finRandom(spec, no, check_mfps)
}

#' The cumulative distribution function (CDF) for the finitized Binomial distribution.
#'
#' \code{pbinom(n, p, N, val, lower.tail, log.p)} computes the CDF for the finitized Binomial distribution at specified value(s).
#'
#' @param n The finitization order. A positive integer (> 0).
#' @param p The success probability for each trial (0 <= p <= 1).
#' @param N The number of trials.
#' @param val A numeric vector of values at which the CDF is computed.
#'            If \code{NULL} (default), the function returns the full CDF over all possible outcomes (0, 1, ..., n).
#' @param lower.tail Logical; if \code{TRUE} (default), probabilities are \eqn{P(X \le x)};
#'                   if \code{FALSE}, probabilities are \eqn{P(X > x)}.
#' @param log.p Logical; if \code{TRUE}, returns cumulative probabilities on the log scale.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return
#' If \code{val} is provided, a \code{data.frame} with two columns:
#' \describe{
#'   \item{\code{val}}{The input values.}
#'   \item{\code{cdf}}{The corresponding cumulative probabilities (or log-probabilities if \code{log.p = TRUE}).}
#' }
#' If \code{val} is \code{NULL}, a \code{data.frame} with all possible values (0, ..., n) and their cumulative probabilities is returned.
#'
#' @examples
#' library(finitization)
#' # CDF evaluated at specific points
#' pbinom(4, 0.5, 4, val = c(0, 2, 4))
#'
#' # Full CDF over all values (0 to 4)
#' pbinom(4, 0.5, 4)
#'
#' # CDF upper tail (P(X > x))
#' pbinom(4, 0.5, 4, lower.tail = FALSE)
#'
#' # CDF on log scale
#' pbinom(4, 0.5, 4, log.p = TRUE)
#'
#' @include utils.R
#' @export
pbinom <- function(n, p, N, val = NULL, lower.tail = TRUE, log.p = FALSE, check_mfps = TRUE) {
    fname <- "pbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(p)) stopMissing("p", fname)
    if (missing(N)) stopMissing("N", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(p, "p", "Binomial", fname, open = FALSE)
    checkIntegerValue(N, "N", fname)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Binomial", n, list("p" = p, "N" = N), fname)
    finCDF(spec, val, lower.tail, log.p, check_mfps)
}

#' The quantile function for the finitized Binomial distribution.
#'
#' \code{qbinom(n, p, N, prob, lower.tail = TRUE, log.p = FALSE)} computes the quantile function for the finitized Binomial distribution.
#'
#' @param n The finitization order. An integer > 0.
#' @param p The success probability for each trial (0 <= p <= 1).
#' @param N The number of trials.
#' @param prob A vector of probabilities (or log-probabilities if \code{log.p = TRUE}) for which the quantiles are computed.
#'             Each probability must be between 0 and 1.
#' @param lower.tail Logical; if TRUE (default) the input probabilities are interpreted as \eqn{P(X \le x)};
#'                   if FALSE, they are interpreted as \eqn{P(X > x)}.
#' @param log.p Logical; if TRUE, the probabilities in \code{prob} are assumed to be given on the logarithmic scale.
#' @param check_mfps Logical; if \code{TRUE} (default), check that the parameter lies in the maximum feasible
#'   parameter space (MFPS), i.e. that all finitized probabilities are non-negative, and stop with an
#'   informative error (reporting the MFPS bounds) if it does not. If \code{FALSE}, the check is turned off:
#'   the values are computed anyway and only a warning is issued when they do not form a probability distribution.
#'
#' @return A numeric vector of quantiles corresponding to the input probabilities. For each probability,
#'         the quantile is defined as the smallest integer \(x\) (from 0 to n) such that the cumulative probability
#'         is at least the provided value.
#'
#' @examples
#' library(finitization)
#' qbinom(4, 0.5, 4, prob = c(0.1, 0.5, 0.9))
#' qbinom(4, 0.5, 4, prob = log(c(0.1, 0.5, 0.9)), lower.tail = TRUE, log.p = TRUE)
#' qbinom(4, 0.5, 4, prob = c(0.1, 0.5, 0.9), lower.tail = FALSE)
#'
#' @include utils.R
#' @export
qbinom <- function(n, p, N, prob, lower.tail = TRUE, log.p = FALSE, check_mfps = TRUE) {
    fname <- "qbinom"
    if (missing(n)) stopMissing("n", fname)
    if (missing(p)) stopMissing("p", fname)
    if (missing(N)) stopMissing("N", fname)
    if (missing(prob)) stopMissing("prob", fname)
    checkIntegerValue(n, "n", fname)
    checkUnitParam(p, "p", "Binomial", fname, open = FALSE)
    checkIntegerValue(N, "N", fname)
    checkFlag(lower.tail, "lower.tail", fname)
    checkFlag(log.p, "log.p", fname)
    checkFlag(check_mfps, "check_mfps", fname)
    spec <- finSpec("Binomial", n, list("p" = p, "N" = N), fname)
    # qbinom() has always returned doubles; keep that for backward compatibility.
    as.numeric(finQuantile(spec, prob, lower.tail, log.p, check_mfps, pname = "prob"))
}

