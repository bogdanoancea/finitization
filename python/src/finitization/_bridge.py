"""Low-level bridge to the R package via rpy2.

Every numerical result comes from the R package; nothing is computed here.
This module only converts arguments to R objects and results back to
NumPy / pandas objects.
"""

from __future__ import annotations

import numpy as np
import pandas as pd

import warnings

from ._rhome import ensure_r_home

ensure_r_home()     # before rpy2 starts R: find R even if it is not on the PATH

import rpy2.robjects as ro  # noqa: E402

from rpy2.robjects import numpy2ri, pandas2ri  # noqa: E402
from rpy2.robjects.conversion import localconverter  # noqa: E402
from rpy2.robjects.packages import PackageNotInstalledError, importr  # noqa: E402


class FinitizationError(ValueError):
    """Raised when the R package signals an error (invalid argument, etc.)."""


_pkg = None


def pkg():
    """Return the R package handle, loading it on first use."""
    global _pkg
    if _pkg is None:
        try:
            _pkg = importr("finitization")
        except PackageNotInstalledError as exc:  # pragma: no cover
            raise ImportError(
                "The R package 'finitization' is not installed in the R "
                "library seen by rpy2 (R_HOME=%s). Install it in R first, "
                "e.g. remotes::install_github('bogdanoancea/finitization')."
                % ro.r("R.home()")[0]
            ) from exc
    return _pkg


def r_version() -> str:
    """Version string of the R package that does the work."""
    pkg()
    return str(ro.r('as.character(packageVersion("finitization"))')[0])


def _num(x):
    """Python scalar / sequence / ndarray -> R double vector (None -> NULL)."""
    if x is None:
        return ro.NULL
    arr = np.atleast_1d(np.asarray(x, dtype=float))
    if arr.ndim != 1:
        raise FinitizationError("expected a scalar or a 1-D sequence")
    return ro.FloatVector(arr.tolist())


def _vals(x):
    """Support values -> R integer vector when integral, else double (None -> NULL)."""
    if x is None:
        return ro.NULL
    arr = np.atleast_1d(np.asarray(x, dtype=float))
    if arr.ndim == 1 and np.all(np.isfinite(arr)) and np.all(arr == np.round(arr)):
        return ro.IntVector(arr.astype(int).tolist())
    return _num(x)


def _int(x, name):
    """Python integer -> R integer scalar, rejecting non-integral values."""
    if isinstance(x, bool) or not isinstance(x, (int, np.integer)):
        if isinstance(x, (float, np.floating)) and float(x).is_integer():
            x = int(x)
        else:
            raise FinitizationError(f"'{name}' must be an integer, got {x!r}")
    return ro.IntVector([int(x)])


def _to_py(obj):
    """R result -> pandas.DataFrame (for data frames) or numpy.ndarray."""
    with localconverter(ro.default_converter + pandas2ri.converter
                        + numpy2ri.converter):
        out = ro.conversion.get_conversion().rpy2py(obj)
    if isinstance(out, pd.DataFrame):
        return out.reset_index(drop=True)
    return np.asarray(out)


_RWRAP = """
function(f, ...) {
  warns <- character()
  value <- tryCatch(
    withCallingHandlers(f(...), warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) structure(conditionMessage(e), class = "fin_error"))
  if (inherits(value, "fin_error"))
    return(list(error = unclass(value), warnings = warns))
  list(value = value, warnings = warns)
}
"""
_rwrap = None


def _run(fun, *args, **kwargs):
    """Call an R function; R errors -> FinitizationError, R warnings -> Python warnings."""
    global _rwrap
    if _rwrap is None:
        _rwrap = ro.r(_RWRAP)
    res = _rwrap(fun, *args, **kwargs)
    names = list(res.names)
    for msg in res[names.index("warnings")]:
        warnings.warn(str(msg), RuntimeWarning, stacklevel=4)
    if "error" in names:
        raise FinitizationError(str(res[names.index("error")][0]))
    return res[names.index("value")]


def call(fname, *args, **kwargs):
    """Call an exported R function and convert its result to Python."""
    return _to_py(_run(getattr(pkg(), fname), *args, **kwargs))


def call_int(fname, *args, **kwargs):
    """Like :func:`call`, for functions returning integer values (q*, r*)."""
    out = call(fname, *args, **kwargs)
    if out.size and np.all(np.isfinite(out)) and np.all(out == np.round(out)):
        out = out.astype(np.int64)
    return out


_capture_output = None


def capture(fname, *args, **kwargs) -> str:
    """Call an R function that prints, and return what it printed."""
    global _capture_output
    if _capture_output is None:
        _capture_output = ro.r("function(f, ...) utils::capture.output(f(...))")
    lines = _run(_capture_output, getattr(pkg(), fname), *args, **kwargs)
    return "\n".join(lines)


def set_seed(seed: int) -> None:
    """Seed R's random number generator (used by the r* generators)."""
    ro.r["set.seed"](_int(seed, "seed"))
