"""Python interface to the R package *finitization*.

This is a thin wrapper: every computation is done by the R package through
rpy2, so results are identical to those obtained in R and there is a single
implementation to maintain.

>>> import finitization as fin
>>> fin.get_poisson_mfps(4)
>>> fin.dpois(4, theta=0.5)
>>> fin.set_seed(1); fin.rpois(4, theta=0.5, no=10)
"""

from ._bridge import FinitizationError, r_version, set_seed
from .api import *  # noqa: F401,F403
from .api import __all__ as _api_all

__version__ = "0.2.0"
__all__ = ["FinitizationError", "r_version", "set_seed"] + list(_api_all)
