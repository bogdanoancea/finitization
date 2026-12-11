
#' Prints and returns the string representation of the density function.
#'
#' Prints and returns the density function for finitized probability distributions.
#'
#' @param n The finitization order.
#' @param val The value of the variable for which the probability density function is printed. If NULL, this function computes the
#' string representation of the pdf for all possible values, i.e. \code{{0 .. n}}.
#' @param params The parameters of the finitized distribution. \code{params} is a named list containing the parameters needed for a specific distribution:
#' the name of an item is the name of the parameters, and the value of an item is the value of the corresponding parameter.
#' @param type The distribution type. It could have one of the values returned by:
#' \itemize{
#' \item getPoissonType()
#' \item getBinomialType()
#' \item getNegativeBinomialType()
#' \item getLogarithmicType()
#' }
#' @param latex if TRUE, a Latex string of the pdf is printed and returned, otherwise the string has the format of an R expression.
#' @keywords internal
#' @return the string representation of the finitized probability distribution function.
printDensity <- function(n, val, params, type, latex) {
    if(is.null(val))
        lim <- 0:n
    else
        lim <- val
    cat(paste0("X", "\t", "pdf\n"))
    result <- c_printDensity(n, lim, params, type, latex)
    k <- 1
    for (i in lim) {
        cat(paste0(i, '\t', result[k], '\n'))
        k <- k + 1
    }
    return(result)
}




#' Signal an error for a missing argument.
#'
#' @param arg Name of the missing argument.
#' @param fname Name of the calling function, used in the error message.
#' @keywords internal
#' @return Does not return; always signals an error.
stopMissing <- function(arg, fname) {
    stop(sprintf("%s(): argument '%s' is missing, with no default.", fname, arg), call. = FALSE)
}

#' Short description of a value for use in error messages.
#'
#' @param x Any R object.
#' @keywords internal
#' @return A character string.
describeValue <- function(x) {
    if (is.null(x)) return("NULL")
    if (length(x) == 0L) return(sprintf("a zero-length %s vector", class(x)[1L]))
    if (length(x) > 1L) return(sprintf("a vector of length %d", length(x)))
    if (is.numeric(x)) return(format(x))
    sprintf("a %s value (%s)", class(x)[1L], format(x))
}

#' Checks that an argument is a single non-negative integer.
#'
#' Checks that \code{no} is a single, finite, integer-valued number greater than or equal to \code{min}.
#' Vectors with more than one element are not allowed. If the check fails, an error with an informative
#' message is signalled.
#'
#' @param no The value to be checked.
#' @param name The name of the argument, used in the error message.
#' @param fname The name of the calling function, used in the error message.
#' @param min The smallest admissible value (default 0).
#' @keywords internal
#' @return Invisibly \code{TRUE} if the check passes; otherwise an error is signalled.
checkIntegerValue <- function(no, name = "no", fname = "finitization", min = 0) {
    if (length(no) != 1L || !is.numeric(no) || !is.finite(no))
        stop(sprintf("%s(): '%s' must be a single integer, not %s.", fname, name, describeValue(no)),
             call. = FALSE)
    if (trunc(no) != no || no < min)
        stop(sprintf("%s(): '%s' must be an integer >= %d, not %s.", fname, name, min, format(no)),
             call. = FALSE)
    invisible(TRUE)
}

#' Checks a distribution parameter that must lie in the unit interval.
#'
#' Checks that \code{x} is a single number in \code{[0, 1]} (or in \code{(0, 1)} when \code{open = TRUE}).
#' This covers \code{theta} (Poisson, Logarithmic), \code{p} (Binomial) and \code{q} (Negative Binomial).
#' Vectors with more than one element are not allowed. If the check fails, an error is signalled.
#'
#' @param x The value to be checked.
#' @param name The name of the parameter, used in the error message.
#' @param family The name of the distribution, used in the error message.
#' @param fname The name of the calling function, used in the error message.
#' @param open If \code{TRUE}, the end points 0 and 1 are excluded.
#' @keywords internal
#' @return Invisibly \code{TRUE} if the check passes; otherwise an error is signalled.
checkUnitParam <- function(x, name, family, fname, open = FALSE) {
    if (length(x) != 1L || !is.numeric(x) || is.na(x))
        stop(sprintf("%s(): the parameter '%s' must be a single number, not %s.",
                     fname, name, describeValue(x)), call. = FALSE)
    ok <- if (open) (x > 0 && x < 1) else (x >= 0 && x <= 1)
    if (!ok)
        stop(sprintf("%s(): the parameter '%s' of the finitized %s distribution must be %s, not %s.",
                     fname, name, family, if (open) "in (0, 1)" else "in [0, 1]", format(x)),
             call. = FALSE)
    invisible(TRUE)
}

#' Checks if the values of the variable are valid.
#'
#' Checks if the values of the variable are valid, i.e. they belong to \code{{0, 1, 2, ... n}}, where
#' \code{n} is the finitization order. If not, an error is signalled.
#'
#' @param n The finitization order of the distribution.
#' @param val A vector with the values of the variable.
#' @param fname The name of the calling function, used in the error message.
#' @keywords internal
#' @return Invisibly \code{TRUE} if all values in \code{val} are integers in \code{{0, 1, 2, ... n}};
#' otherwise an error is signalled.
checkVals <- function(n, val, fname = "finitization") {
    if (!is.numeric(val) || anyNA(val) || any(!is.finite(val)) || any(trunc(val) != val) ||
        any(val < 0) || any(val > n))
        stop(sprintf("%s(): 'val' must be an integer or a vector of integers between 0 and %d.", fname, n),
             call. = FALSE)
    invisible(TRUE)
}

#' Checks a logical flag.
#'
#' @param x The value to be checked.
#' @param name The name of the argument, used in the error message.
#' @param fname The name of the calling function, used in the error message.
#' @keywords internal
#' @return Invisibly \code{TRUE} if \code{x} is \code{TRUE} or \code{FALSE}; otherwise an error is signalled.
checkFlag <- function(x, name, fname) {
    if (!(isTRUE(x) || isFALSE(x)))
        stop(sprintf("%s(): '%s' must be TRUE or FALSE.", fname, name), call. = FALSE)
    invisible(TRUE)
}

## ---------------------------------------------------------------------------
## Maximum feasible parameter space (MFPS): cache and runtime check
## ---------------------------------------------------------------------------

.mfpsCache <- new.env(parent = emptyenv())

#' Cached MFPS bounds.
#'
#' The MFPS bounds are found numerically by \code{findSolutions()}, which is slow (it scans a dense grid).
#' Bounds are therefore computed once per (family, n, other parameters) and stored for the rest of the session.
#'
#' @param key A character key identifying the family and its shape parameters.
#' @param compute A function with no arguments that computes the bounds.
#' @keywords internal
#' @return A numeric vector \code{c(lower, upper)}.
cachedMFPS <- function(key, compute) {
    if (exists(key, envir = .mfpsCache, inherits = FALSE))
        return(get(key, envir = .mfpsCache, inherits = FALSE))
    bounds <- compute()
    assign(key, bounds, envir = .mfpsCache)
    bounds
}

#' Clears the cache of MFPS bounds (and the cache of finitized pmfs).
#'
#' @keywords internal
#' @return Invisibly \code{NULL}.
clearMFPSCache <- function() {
    rm(list = ls(envir = .mfpsCache, all.names = TRUE), envir = .mfpsCache)
    rm(list = ls(envir = .pmfCache, all.names = TRUE), envir = .pmfCache)
    invisible(NULL)
}

.pmfCache <- new.env(parent = emptyenv())
.pmfCacheMax <- 1000L

#' Cached finitized pmf.
#'
#' Building the symbolic pmf costs from about 0.1 ms (Poisson) to about 1 ms (Logarithmic) per
#' call, far more than drawing a few values. The probabilities of \code{0:n} are therefore stored
#' per (family, n, parameter values), so that repeated calls with the same parameters skip the
#' symbolic step. The stored values are the ones \code{c_d()} returns, so results are unchanged.
#' The cache is emptied when it holds more than \code{.pmfCacheMax} entries.
#'
#' @param spec A specification from \code{finSpec()}.
#' @keywords internal
#' @return A numeric vector with the probabilities of \code{0:n}.
cachedPMF <- function(spec) {
    # The parameter names are fixed for each family, so the type, n and the exact (hex) values suffice.
    key <- paste(c(spec$type, spec$n, sprintf("%a", as.double(unlist(spec$params, use.names = FALSE)))),
                 collapse = "|")
    pmf <- .pmfCache[[key]]
    if (is.null(pmf)) {
        pmf <- c_d(spec$n, seq(0, spec$n), spec$params, spec$type)
        if (length(.pmfCache) >= .pmfCacheMax)
            rm(list = ls(envir = .pmfCache, all.names = TRUE), envir = .pmfCache)
        assign(key, pmf, envir = .pmfCache)
    }
    pmf
}

#' Moves a computed MFPS upper bound inside the MFPS.
#'
#' A computed root is accurate only to a few units in the last place (or to the tolerance of the
#' root search), so the double returned as the upper bound may lie just outside the MFPS, where
#' the finitized pmf has a tiny negative probability that the MFPS check of the d/p/q/r functions
#' rejects. This function lowers the bound by steps that start at one unit in the last place and
#' double each time, until the pmf at the bound passes the check, so the bound itself is accepted.
#'
#' @param bounds The computed bounds \code{c(lower, upper)}.
#' @param n The finitization order.
#' @param params A named list with the other parameters of the family (may be empty).
#' @param pname The name of the parameter that the bounds refer to.
#' @param type The distribution type code.
#' @keywords internal
#' @return The bounds with the upper bound moved inside the MFPS if needed.
feasibleBounds <- function(bounds, n, params, pname, type) {
    upper <- bounds[2L]
    if (!is.finite(upper)) return(bounds)
    ok <- function(x) {
        par <- list(x)
        names(par) <- pname
        pmf <- c_d(n, seq(0, n), c(par, params), type)
        all(is.finite(pmf) & pmf >= 0 & pmf <= 1)
    }
    # The adjustment is meant for round-off only: never move the bound by more than about
    # 1e-9 in relative terms (30 doublings of one ulp) or below the lower bound. If the pmf
    # still fails the check, something else is wrong, so keep the computed bound.
    computed <- upper
    step <- .Machine$double.eps * upper
    for (i in seq_len(30L)) {
        if (ok(upper)) {
            bounds[2L] <- upper
            return(bounds)
        }
        if (upper - step <= bounds[1L]) break
        upper <- upper - step
        step <- 2 * step
    }
    bounds[2L] <- computed
    bounds
}

#' Description of a finitized distribution used by the d/p/q/r engines.
#'
#' @param family One of \code{"Poisson"}, \code{"Logarithmic"}, \code{"Binomial"}, \code{"NegativeBinomial"}.
#' @param n The finitization order.
#' @param params The named list of parameters passed to the C++ code.
#' @param fname The name of the calling function, used in messages.
#' @keywords internal
#' @return A list.
finSpec <- function(family, n, params, fname) {
    spec <- switch(family,
        Poisson = list(type = getPoissonType(), label = "Poisson", pname = "theta",
                       mfps = function() getPoissonMFPS(n),
                       mfps_call = sprintf("getPoissonMFPS(%d)", n),
                       shape = ""),
        Logarithmic = list(type = getLogarithmicType(), label = "Logarithmic", pname = "theta",
                           mfps = function() getLogarithmicMFPS(n),
                           mfps_call = sprintf("getLogarithmicMFPS(%d)", n),
                           shape = ""),
        Binomial = list(type = getBinomialType(), label = "Binomial", pname = "p",
                        mfps = function() getBinomialMFPS(n, params$N),
                        mfps_call = sprintf("getBinomialMFPS(%d, %d)", n, params$N),
                        shape = sprintf(" and N = %d", params$N)),
        NegativeBinomial = list(type = getNegativeBinomialType(), label = "Negative Binomial", pname = "q",
                                mfps = function() getNegativeBinomialMFPS(n, params$k),
                                mfps_call = sprintf("getNegativeBinomialMFPS(%d, %d)", n, params$k),
                                shape = sprintf(" and k = %d", params$k))
    )
    spec$n <- n
    spec$params <- params
    spec$fname <- fname
    spec
}

#' Checks that a finitized pmf is a probability distribution (MFPS check).
#'
#' A parameter lies in the maximum feasible parameter space (MFPS) exactly when all finitized probabilities
#' \eqn{P(X = x), x = 0, \ldots, n}, are non-negative (they always sum to 1). This function checks that
#' condition directly on the pmf, which costs one pass over \code{n + 1} numbers. When the check fails and
#' \code{check_mfps = TRUE}, it signals an error that reports the MFPS bounds (computed once and cached).
#' When \code{check_mfps = FALSE}, it only issues a warning.
#'
#' @param pmf The finitized probabilities for \code{0:n}.
#' @param spec The distribution description returned by \code{finSpec()}.
#' @param check_mfps Logical; if \code{TRUE} signal an error, otherwise a warning.
#' @keywords internal
#' @return Invisibly \code{TRUE} if the pmf is valid.
checkMFPS <- function(pmf, spec, check_mfps = TRUE) {
    bad <- which(!is.finite(pmf) | pmf < 0 | pmf > 1)
    if (!length(bad))
        return(invisible(TRUE))

    i <- bad[1L]
    pval <- spec$params[[spec$pname]]
    what <- sprintf("%s = %s is outside the maximum feasible parameter space (MFPS) of the finitized %s distribution with n = %d%s",
                    spec$pname, format(pval), spec$label, spec$n, spec$shape)
    why <- sprintf("the finitized probability P(X = %d) = %s is %s", i - 1L, format(signif(pmf[i], 4)),
                   if (is.finite(pmf[i]) && pmf[i] > 1) "greater than 1" else if (is.finite(pmf[i])) "negative" else "not finite")

    if (!check_mfps) {
        warning(sprintf("%s(): %s: %s, so the returned values are not a probability distribution.",
                        spec$fname, what, why), call. = FALSE)
        return(invisible(FALSE))
    }

    bounds <- tryCatch(spec$mfps(), error = function(e) NULL)
    range_txt <- if (length(bounds) == 2L && all(is.finite(bounds)))
        sprintf(" The MFPS is [%s, %s] (see %s).", format(signif(bounds[1L], 6)),
                format(signif(bounds[2L], 6)), spec$mfps_call)
    else
        sprintf(" See %s.", spec$mfps_call)
    stop(sprintf("%s(): %s: %s.%s Use a value of '%s' inside the MFPS, or set check_mfps = FALSE to compute the values anyway.",
                 spec$fname, what, why, range_txt, spec$pname), call. = FALSE)
}

## ---------------------------------------------------------------------------
## Shared engines for the d/p/q/r functions
## ---------------------------------------------------------------------------

#' Finitized pmf over the whole support, with the MFPS check.
#'
#' @param spec The distribution description returned by \code{finSpec()}.
#' @param check_mfps Logical; see \code{checkMFPS()}.
#' @keywords internal
#' @return A numeric vector with the probabilities of \code{0:n}.
finPMF <- function(spec, check_mfps) {
    pmf <- cachedPMF(spec)
    checkMFPS(pmf, spec, check_mfps)
    pmf
}

#' Engine of the density functions.
#' @param spec,val,log,check_mfps See the exported density functions.
#' @keywords internal
#' @return A \code{data.frame} with columns \code{val} and \code{prob}.
finDensity <- function(spec, val, log, check_mfps) {
    if (!is.null(val))
        checkVals(spec$n, val, spec$fname)
    pmf <- finPMF(spec, check_mfps)
    lim <- if (is.null(val)) seq(0, spec$n) else val
    d <- pmf[lim + 1]
    if (log)
        d <- suppressWarnings(base::log(d))
    data.frame(val = lim, prob = d)
}

#' Engine of the cumulative distribution functions.
#' @param spec,val,lower.tail,log.p,check_mfps See the exported CDF functions.
#' @keywords internal
#' @return A \code{data.frame} with columns \code{val} and \code{cdf}.
finCDF <- function(spec, val, lower.tail, log.p, check_mfps) {
    if (!is.null(val))
        checkVals(spec$n, val, spec$fname)
    pmf <- finPMF(spec, check_mfps)
    cum_probs <- cumsum(pmf)
    if (!lower.tail)
        cum_probs <- 1 - cum_probs
    lim <- if (is.null(val)) seq(0, spec$n) else val
    cdf <- cum_probs[lim + 1]
    if (log.p)
        cdf <- suppressWarnings(base::log(cdf))
    data.frame(val = lim, cdf = cdf)
}

#' Engine of the quantile functions.
#' @param spec,lower.tail,log.p,check_mfps See the exported quantile functions.
#' @param p The probabilities.
#' @param pname The name of the probability argument in the calling function, for messages.
#' @keywords internal
#' @return An integer vector of quantiles.
finQuantile <- function(spec, p, lower.tail, log.p, check_mfps, pname = "p") {
    if (!is.numeric(p))
        stop(sprintf("%s(): argument '%s' must be numeric.", spec$fname, pname), call. = FALSE)
    if (log.p)
        p <- exp(p)
    if (!lower.tail)
        p <- 1 - p
    if (any(p < 0 | p > 1, na.rm = TRUE))
        stop(sprintf("%s(): Probabilities in '%s' must be between 0 and 1.", spec$fname, pname), call. = FALSE)

    pmf <- finPMF(spec, check_mfps)
    supp <- seq(0, spec$n)
    cum_probs <- cumsum(pmf)
    vapply(p, function(prob) {
        if (is.na(prob)) return(NA_integer_)
        if (prob == 1) return(as.integer(spec$n))
        ix <- which(cum_probs >= prob)[1]
        if (is.na(ix)) NA_integer_ else as.integer(supp[ix])
    }, integer(1))
}

#' Engine of the random generation functions.
#'
#' With \code{check_mfps = TRUE} the sampler refuses negative probabilities and the error is turned into
#' the informative MFPS error (the pmf and the bounds are only computed on that error path, so valid
#' calls pay nothing). With \code{check_mfps = FALSE} negative probabilities are set to 0 and the rest
#' renormalized, with a warning (this is what version 0.1.0 did silently).
#'
#' @param spec,no,check_mfps See the exported random generation functions.
#' @keywords internal
#' @return An integer vector.
finRandom <- function(spec, no, check_mfps) {
    pmf <- cachedPMF(spec)
    if (!check_mfps)
        return(rvalues_pmf(pmf, no, allow_negative = TRUE))
    tryCatch(
        rvalues_pmf(pmf, no, allow_negative = FALSE),
        error = function(e) {
            if (grepl("negative", conditionMessage(e), fixed = TRUE))
                finPMF(spec, check_mfps = TRUE)   # signals the informative MFPS error
            stop(e)
        }
    )
}

#' Find maximum feasible parameter space (MFPS) bounds
#'
#' This helper locates the two rightmost roots of the polynomial
#' \eqn{pdf(n-1)} that define the maximum feasible parameter space (MFPS)
#' of a finitized distribution.
#'
#' The algorithm works in two stages:
#' \enumerate{
#'   \item An initial dense search in the interval \code{[lower, upper]} using
#'   \code{\link[rootSolve]{uniroot.all}}, keeping only the two largest roots.
#'   Endpoints are treated as roots if the function value is numerically close
#'   to zero (within \code{eps_endpoint}).
#'   \item If the largest root may lie to the right of \code{upper}, the search
#'   expands rightward in geometrically increasing segments, first with a coarse
#'   grid then refined with a finer grid. Expansion stops when no additional
#'   roots are found or when \code{max_upper} is reached.
#' }
#'
#' The result is the interval \eqn{[\mathrm{LL}, \mathrm{UL}]}, where \eqn{UL}
#' is the largest detected root and \eqn{LL} is the second-largest root (or
#' \eqn{0} if only one root is found).
#'
#' @param func A function of one variable (typically \code{theta}) representing
#'   the polynomial \eqn{pdf(n-1)} whose roots determine the MFPS.
#' @param lower Numeric, left endpoint of the initial search interval
#'   (default \code{0}).
#' @param upper Numeric, right endpoint of the initial search interval
#'   (default \code{1}).
#' @param eps_endpoint Numeric tolerance for treating an endpoint as a root
#'   (default \code{1e-10}).
#' @param tol Numeric tolerance passed to \code{\link[rootSolve]{uniroot.all}}
#'   (default \code{1e-8}).
#' @param initial_n Integer grid size for the initial dense search in
#'   \code{[lower, upper]} (default \code{1e7}).
#' @param growth Numeric growth factor for rightward expansion (default \code{2}).
#' @param max_upper Maximum right endpoint for expansion (default \code{1}).
#' @param coarse_pts Number of coarse grid points in rightward probing
#'   (default \code{256}).
#' @param fine_pts Number of fine grid points in rightward probing
#'   (default \code{4096}).
#'
#' @return A numeric vector of length two: \code{c(LL, UL)}, the lower and upper
#'   bounds of the maximum feasible parameter space. Returns \code{c(NA, NA)}
#'   if no roots are found.
#'
#' @keywords internal
#'
#' @examples
#' ## Example 1: Well-conditioned polynomial with exact roots at 0 and 1
#' f1 <- function(theta) (2.2e-16) * theta^12 * (1 - theta)
#' findSolutions <- getFromNamespace("findSolutions", "finitization")
#' findSolutions(f1, initial_n = 1e5, tol = 1e-10)
#'
#' ## Example 2: Endpoint snapping (near-zero at 0 and 1 within eps)
#' f2 <- function(theta) 1e-14 * theta^8 * (theta - 1) + 1e-20
#' findSolutions <- getFromNamespace("findSolutions", "finitization")
#' # Treat endpoint values within eps as zeros:
#' findSolutions(f2, eps_endpoint = 1e-12, initial_n = 2e5)
#'
#' ## Example 3: Largest root beyond 1 → rightward expansion finds it
#' ##            (toy function with roots near 0.3 and 1.2)
#' f3 <- function(theta) (theta - 0.3) * (theta - 1.2)
#' findSolutions <- getFromNamespace("findSolutions", "finitization")
#' # Start in [0,1], then expand to the right up to max_upper = 2
#' findSolutions(f3, lower = 0, upper = 1, max_upper = 2,
#'               initial_n = 2e5, coarse_pts = 128L, fine_pts = 1024L)
#'
#' ## Example 4 (MFPS flavor): A PSD-style series truncated to n-1
#' ## Suppose pdf(n-1) reduces to a low-degree polynomial in theta:
#' f4 <- function(theta) 1 - 4*theta + 10*theta^2 - 20*theta^3 + 35*theta^4
#' findSolutions <- getFromNamespace("findSolutions", "finitization")
#' # Return the two rightmost admissible theta values as MFPS bounds
#' findSolutions(f4, lower = 0, upper = 1, initial_n = 1e7, tol = 1e-10)
#' @importFrom utils tail
findSolutions <- function(func,
                          lower = 0, upper = 1,
                          eps_endpoint = 1e-10,  # treat endpoint as root if |f| <= eps
                          tol = 1e-8,            # uniroot() tolerance
                          initial_n = 1e7,       # grid points in [lower, upper]
                          growth = 2,            # rightward geometric growth
                          max_upper = 1e0,       # cap for right expansion
                          coarse_pts = 256L,     # coarse grid per right segment
                          fine_pts   = 4096L) {  # fine grid after coarse hit
    stopifnot(lower < upper, growth > 1,
              initial_n >= 1e3, coarse_pts >= 16L, fine_pts > coarse_pts)

    f0 <- suppressWarnings(func(lower))
    f1 <- suppressWarnings(func(upper))
    # Decide if endpoints are (near) roots
    has0 <- is.finite(f0) && abs(f0) <= eps_endpoint
    has1 <- is.finite(f1) && abs(f1) <= eps_endpoint


    # --- helper from above ---
    last_two_roots_in <- function(a, b, m) {
        inset <- max(.Machine$double.eps^(1/4), (b - a) * 1e-12)
        a2 <- a + inset; b2 <- b - inset
        if (!(a2 < b2)) return(numeric(0))

        roots <- tryCatch(
            rootSolve::uniroot.all(func, c(a2, b2), n = as.integer(m), tol = tol),
            error = function(e) numeric(0)
        )

        fa <- suppressWarnings(func(a))
        if (is.finite(fa) && abs(fa) <= eps_endpoint) roots <- c(a, roots)
        fb <- suppressWarnings(func(b))
        if (is.finite(fb) && abs(fb) <= eps_endpoint) roots <- c(roots, b)

        roots <- sort(unique(roots))
        if (length(roots) > 2L) roots <- tail(roots, 2L)
        roots
    }

    # 1) Initial dense scan on [lower, upper]
    roots <- last_two_roots_in(lower, upper, m = as.integer(initial_n))
    # If still fewer than 2 roots, snap endpoints when they are (near) zeros
    if (length(roots) < 2L) {
        fU <- suppressWarnings(func(upper))
        if (is.finite(fU) && abs(fU) <= eps_endpoint) roots <- sort(unique(c(roots, upper)))
    }
    if (length(roots) < 2L) {
        fL <- suppressWarnings(func(lower))
        if (is.finite(fL) && abs(fL) <= eps_endpoint) roots <- sort(unique(c(roots, lower)))
    }
    roots <- sort(unique(roots))

    # Initialize LL, UL (two rightmost roots known so far)
    # if (length(roots) == 0L) {
    #     LL <- NA_real_; UL <- NA_real_
    # } else if (length(roots) == 1L) {
    #     LL <- min(lower, roots[1L]); UL <- roots[1L]
    # } else {
    #     LL <- roots[length(roots) - 1L]
    #     UL <- roots[length(roots)]
    # }


    roots_all <- c(if (has0) lower else NULL,
                   roots,
                   if (has1) upper else NULL)

    if (!length(roots_all)) {
        LL<- NA_real_; UL <- NA_real_
    }
    if(length(roots_all) == 1)
        LL = 0
    else
        LL <- min(roots_all)
    UL <- max(roots_all)

    # 2) Expand to the right only if needed (coarse→fine)
    a <- upper
    b <- min(max_upper, max(upper * growth, upper + 1))
    while (a < max_upper) {
        coarse_roots <- last_two_roots_in(a, b, m = as.integer(coarse_pts))
        if (!length(coarse_roots)) break  # no sign change → stop

        fine_roots <- last_two_roots_in(a, b, m = as.integer(fine_pts))
        if (length(fine_roots)) {
            candidates <- sort(unique(c(LL, UL, fine_roots)))
            if (length(candidates) == 1L) {
                LL <- min(lower, candidates[1L]); UL <- candidates[1L]
            } else {
                LL <- candidates[length(candidates) - 1L]
                UL <- candidates[length(candidates)]
            }
        }

        a <- b
        b <- min(max_upper, b * growth)
        if (b <= a) break
    }

    c(LL, UL)
}

normalize_expr <- function(expr) {
    expr <- gsub(" ", "", expr)        # remove spaces
    expr <- gsub("\\^1\\b", "", expr)    # drop power of 1
    expr <- gsub("\\*1\\b", "", expr)    # drop *1
    expr
}
