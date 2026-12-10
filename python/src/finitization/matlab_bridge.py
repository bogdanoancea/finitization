"""Entry point used by the MATLAB interface (the ``matlab/`` folder of the
package repository).

MATLAB calls :func:`call` through its built-in ``py.`` interface. The function
looks up the public Python function of the same name, which itself calls the R
package, and repackages the result in types that MATLAB converts without
loss: ``array.array('d')`` for numbers and ``str`` for text. Nothing is
computed here. R warnings are collected and returned so that MATLAB can show
them with ``warning``; errors propagate as :class:`FinitizationError`.

Underscore-prefixed names cannot be reached from MATLAB, hence the public
module name.
"""

from __future__ import annotations

import array
import warnings

import numpy as np
import pandas as pd

from . import api
from ._bridge import FinitizationError, r_version, set_seed

_ALLOWED = set(api.__all__) | {"set_seed", "r_version"}
_FUNCS = {"set_seed": set_seed, "r_version": r_version}


def _dvec(x):
    """Any numeric sequence -> array.array of doubles (MATLAB: double(...))."""
    return array.array("d", np.asarray(x, dtype=float).ravel().tolist())


def _kwarg(value):
    """Convert one MATLAB-supplied argument to what the Python API expects."""
    if isinstance(value, (array.array, memoryview)):
        return list(value)
    return value


def call(name, args=(), kwargs=None):
    """Call ``finitization.<name>(*args, **kwargs)`` and repackage the result.

    Returns a dict with keys

    * ``kind``: ``"table"``, ``"array"``, ``"text"`` or ``"none"``;
    * ``columns``: column names (tables only);
    * ``data``: list of ``array.array('d')``, one per column (tables), a
      single ``array.array('d')`` (arrays) or a ``str`` (text);
    * ``warnings``: list of R warning messages.
    """
    name = str(name)
    if name not in _ALLOWED:
        raise FinitizationError(f"unknown finitization function '{name}'")
    fun = _FUNCS.get(name) or getattr(api, name)
    args = [_kwarg(a) for a in (args or ())]
    kwargs = {str(k): _kwarg(v) for k, v in dict(kwargs or {}).items()}

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        value = fun(*args, **kwargs)
    msgs = [str(w.message) for w in caught]

    if value is None:
        return {"kind": "none", "data": None, "warnings": msgs}
    if isinstance(value, str):
        return {"kind": "text", "data": value, "warnings": msgs}
    if isinstance(value, pd.DataFrame):
        cols = [str(c) for c in value.columns]
        return {"kind": "table", "columns": cols,
                "data": [_dvec(value[c].to_numpy()) for c in value.columns],
                "warnings": msgs}
    return {"kind": "array", "data": _dvec(value), "warnings": msgs}
