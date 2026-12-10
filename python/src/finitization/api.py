"""Public API: d/p/q/r functions and MFPS getters for the four families.

Each function is a thin call into the R package of the same name; argument
names follow R, with dots replaced by underscores (``lower.tail`` ->
``lower_tail``, ``log.p`` -> ``log_p``).
"""
from ._bridge import _int, _num, _vals, call, call_int, capture
__all__ = []


def dpois(n, theta, val=None, log=False, check_mfps=True):
    """Probability mass function of the finitized Poisson distribution.

    Parameters
    ----------
    n : finitization order (non-negative integer).
    theta : Poisson parameter.
    val : values at which to evaluate; ``None`` means 0..n.
    log : return log-probabilities.
    check_mfps : stop if the parameter is outside the MFPS.

    Returns
    -------
    pandas.DataFrame with columns ``val`` and ``prob``.
    """
    return call("dpois", _int(n, "n"), _num(theta), val=_vals(val),
                log=bool(log), check_mfps=bool(check_mfps))


def ppois(n, theta, val=None, lower_tail=True, log_p=False, check_mfps=True):
    """Cumulative distribution function of the finitized Poisson distribution.

    Returns a pandas.DataFrame with columns ``val`` and ``cdf``.
    """
    return call("ppois", _int(n, "n"), _num(theta), val=_vals(val),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def qpois(n, theta, p, lower_tail=True, log_p=False, check_mfps=True):
    """Quantile function of the finitized Poisson distribution.

    Returns a numpy.ndarray of integer quantiles, one per element of ``p``.
    """
    return call_int("qpois", _int(n, "n"), _num(theta), _num(p),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def rpois(n, theta, no, check_mfps=True):
    """Draw ``no`` random variates from the finitized Poisson distribution.

    Uses R's random number generator; call :func:`finitization.set_seed`
    for reproducible draws (the same seed gives the same draws as in R).
    Returns a numpy.ndarray of integers.
    """
    return call_int("rpois", _int(n, "n"), _num(theta), _int(no, "no"),
                check_mfps=bool(check_mfps))


def get_poisson_mfps(n):
    """Maximum feasible parameter space (lower, upper) of the finitized Poisson distribution."""
    return call("getPoissonMFPS", _int(n, "n"))


def finitized_poisson_density(n, val=None, latex=False):
    """Symbolic finitized Poisson pmf, as the text printed by R."""
    return capture("printFinitizedPoissonDensity", _int(n, "n"), val=_vals(val), latex=bool(latex))


getPoissonMFPS = get_poisson_mfps
printFinitizedPoissonDensity = finitized_poisson_density

__all__ += ["dpois", "ppois", "qpois", "rpois", "get_poisson_mfps",
            "finitized_poisson_density", "getPoissonMFPS", "printFinitizedPoissonDensity"]


def dbinom(n, p, N, val=None, log=False, check_mfps=True):
    """Probability mass function of the finitized binomial distribution.

    Parameters
    ----------
    n : finitization order (non-negative integer).
    p : success probability.
    N : number of trials of the parent binomial.
    val : values at which to evaluate; ``None`` means 0..n.
    log : return log-probabilities.
    check_mfps : stop if the parameter is outside the MFPS.

    Returns
    -------
    pandas.DataFrame with columns ``val`` and ``prob``.
    """
    return call("dbinom", _int(n, "n"), _num(p), _int(N, "N"), val=_vals(val),
                log=bool(log), check_mfps=bool(check_mfps))


def pbinom(n, p, N, val=None, lower_tail=True, log_p=False, check_mfps=True):
    """Cumulative distribution function of the finitized binomial distribution.

    Returns a pandas.DataFrame with columns ``val`` and ``cdf``.
    """
    return call("pbinom", _int(n, "n"), _num(p), _int(N, "N"), val=_vals(val),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def qbinom(n, p, N, prob, lower_tail=True, log_p=False, check_mfps=True):
    """Quantile function of the finitized binomial distribution.

    Returns a numpy.ndarray of integer quantiles, one per element of ``prob``.
    """
    return call_int("qbinom", _int(n, "n"), _num(p), _int(N, "N"), _num(prob),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def rbinom(n, p, N, no, check_mfps=True):
    """Draw ``no`` random variates from the finitized binomial distribution.

    Uses R's random number generator; call :func:`finitization.set_seed`
    for reproducible draws (the same seed gives the same draws as in R).
    Returns a numpy.ndarray of integers.
    """
    return call_int("rbinom", _int(n, "n"), _num(p), _int(N, "N"), _int(no, "no"),
                check_mfps=bool(check_mfps))


def get_binomial_mfps(n, N):
    """Maximum feasible parameter space (lower, upper) of the finitized binomial distribution."""
    return call("getBinomialMFPS", _int(n, "n"), _int(N, "N"))


def finitized_binomial_density(n, N, val=None, latex=False):
    """Symbolic finitized binomial pmf, as the text printed by R."""
    return capture("printFinitizedBinomialDensity", _int(n, "n"), _int(N, "N"), val=_vals(val), latex=bool(latex))


getBinomialMFPS = get_binomial_mfps
printFinitizedBinomialDensity = finitized_binomial_density

__all__ += ["dbinom", "pbinom", "qbinom", "rbinom", "get_binomial_mfps",
            "finitized_binomial_density", "getBinomialMFPS", "printFinitizedBinomialDensity"]


def dnegbinom(n, q, k, val=None, log=False, check_mfps=True):
    """Probability mass function of the finitized negative binomial distribution.

    Parameters
    ----------
    n : finitization order (non-negative integer).
    q : parameter of the negative binomial.
    k : number of successes of the parent negative binomial.
    val : values at which to evaluate; ``None`` means 0..n.
    log : return log-probabilities.
    check_mfps : stop if the parameter is outside the MFPS.

    Returns
    -------
    pandas.DataFrame with columns ``val`` and ``prob``.
    """
    return call("dnegbinom", _int(n, "n"), _num(q), _int(k, "k"), val=_vals(val),
                log=bool(log), check_mfps=bool(check_mfps))


def pnegbinom(n, q, k, val=None, lower_tail=True, log_p=False, check_mfps=True):
    """Cumulative distribution function of the finitized negative binomial distribution.

    Returns a pandas.DataFrame with columns ``val`` and ``cdf``.
    """
    return call("pnegbinom", _int(n, "n"), _num(q), _int(k, "k"), val=_vals(val),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def qnegbinom(n, q, k, p, lower_tail=True, log_p=False, check_mfps=True):
    """Quantile function of the finitized negative binomial distribution.

    Returns a numpy.ndarray of integer quantiles, one per element of ``p``.
    """
    return call_int("qnegbinom", _int(n, "n"), _num(q), _int(k, "k"), _num(p),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def rnegbinom(n, q, k, no, check_mfps=True):
    """Draw ``no`` random variates from the finitized negative binomial distribution.

    Uses R's random number generator; call :func:`finitization.set_seed`
    for reproducible draws (the same seed gives the same draws as in R).
    Returns a numpy.ndarray of integers.
    """
    return call_int("rnegbinom", _int(n, "n"), _num(q), _int(k, "k"), _int(no, "no"),
                check_mfps=bool(check_mfps))


def get_negative_binomial_mfps(n, k):
    """Maximum feasible parameter space (lower, upper) of the finitized negative binomial distribution."""
    return call("getNegativeBinomialMFPS", _int(n, "n"), _int(k, "k"))


def finitized_negative_binomial_density(n, k, val=None, latex=False):
    """Symbolic finitized negative binomial pmf, as the text printed by R."""
    return capture("printFinitizedNegativeBinomialDensity", _int(n, "n"), _int(k, "k"), val=_vals(val), latex=bool(latex))


getNegativeBinomialMFPS = get_negative_binomial_mfps
printFinitizedNegativeBinomialDensity = finitized_negative_binomial_density

__all__ += ["dnegbinom", "pnegbinom", "qnegbinom", "rnegbinom", "get_negative_binomial_mfps",
            "finitized_negative_binomial_density", "getNegativeBinomialMFPS", "printFinitizedNegativeBinomialDensity"]


def dlog(n, theta, val=None, log=False, check_mfps=True):
    """Probability mass function of the finitized logarithmic distribution.

    Parameters
    ----------
    n : finitization order (non-negative integer).
    theta : logarithmic-series parameter.
    val : values at which to evaluate; ``None`` means 0..n.
    log : return log-probabilities.
    check_mfps : stop if the parameter is outside the MFPS.

    Returns
    -------
    pandas.DataFrame with columns ``val`` and ``prob``.
    """
    return call("dlog", _int(n, "n"), _num(theta), val=_vals(val),
                log=bool(log), check_mfps=bool(check_mfps))


def plog(n, theta, val=None, lower_tail=True, log_p=False, check_mfps=True):
    """Cumulative distribution function of the finitized logarithmic distribution.

    Returns a pandas.DataFrame with columns ``val`` and ``cdf``.
    """
    return call("plog", _int(n, "n"), _num(theta), val=_vals(val),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def qlog(n, theta, p, lower_tail=True, log_p=False, check_mfps=True):
    """Quantile function of the finitized logarithmic distribution.

    Returns a numpy.ndarray of integer quantiles, one per element of ``p``.
    """
    return call_int("qlog", _int(n, "n"), _num(theta), _num(p),
                **{"lower.tail": bool(lower_tail), "log.p": bool(log_p)},
                check_mfps=bool(check_mfps))


def rlog(n, theta, no, check_mfps=True):
    """Draw ``no`` random variates from the finitized logarithmic distribution.

    Uses R's random number generator; call :func:`finitization.set_seed`
    for reproducible draws (the same seed gives the same draws as in R).
    Returns a numpy.ndarray of integers.
    """
    return call_int("rlog", _int(n, "n"), _num(theta), _int(no, "no"),
                check_mfps=bool(check_mfps))


def get_logarithmic_mfps(n):
    """Maximum feasible parameter space (lower, upper) of the finitized logarithmic distribution."""
    return call("getLogarithmicMFPS", _int(n, "n"))


def finitized_logarithmic_density(n, val=None, latex=False):
    """Symbolic finitized logarithmic pmf, as the text printed by R."""
    return capture("printFinitizedLogarithmicDensity", _int(n, "n"), val=_vals(val), latex=bool(latex))


getLogarithmicMFPS = get_logarithmic_mfps
printFinitizedLogarithmicDensity = finitized_logarithmic_density

__all__ += ["dlog", "plog", "qlog", "rlog", "get_logarithmic_mfps",
            "finitized_logarithmic_density", "getLogarithmicMFPS", "printFinitizedLogarithmicDensity"]
