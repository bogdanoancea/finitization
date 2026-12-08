# finitization 0.2.0

## Runtime check of the maximum feasible parameter space (MFPS)

* All d/p/q/r functions gain an argument `check_mfps = TRUE`. By default they stop
  with an informative error when the parameter lies outside the MFPS, i.e. when some
  finitized probability is negative. The error names the parameter, the offending
  probability and the MFPS bounds (from `get<Family>MFPS()`). With
  `check_mfps = FALSE` the d/p/q functions return the values with a warning, and the
  r functions sample from the pmf with the negative values set to 0, with a warning.
* The check is done on the finitized pmf itself, which the functions compute anyway,
  so it adds no measurable cost (see `benchmarks/mfps_check_timing.R`). The MFPS
  bounds are only computed when the check fails, and are cached for the session.
  `get<Family>MFPS()` also use the cache.

## Numerical accuracy

* The symbolic finitized pmf is now evaluated in multiple-precision arithmetic (GiNaC/CLN):
  the parameter is substituted as the exact rational value of the double, and the expression
  is evaluated with 40, 80, 160, ... significant digits until two successive results agree to
  double precision. For small parameter values the pmf is a sum of large terms that nearly
  cancel, and double-precision evaluation left round-off noise larger than the true value, so
  some probabilities came out negative; a fixed precision is not enough either, because the
  cancellation grows as the parameter decreases. Small probabilities are now returned with full
  relative accuracy instead of being set to 0 (values below about 1.4e-14 used to be zeroed),
  so `log = TRUE` gives finite log-probabilities. Results inside the MFPS are otherwise
  unchanged to double precision.
* Each `get<Family>MFPS()` function now lowers the computed upper bound, by at most a few
  units in the last place, until the pmf at the bound passes the MFPS check, so that the
  reported bound is accepted by the d/p/q/r functions (e.g. `getBinomialMFPS(1, 25)` returned
  a double just above 1/25).
* `getLogarithmicMFPS()` now returns a lower bound of 0 for every `n`. The positive
  lower bounds reported for `n >= 4` (e.g. 0.000179 for `n = 4`) were zero crossings of
  round-off noise, not real bounds.
* `getLogarithmicMFPS()` now computes the upper bound to near machine precision. The
  bound is the root of `pdf(n - 1)`, which the previous version located by a double-precision
  search on the symbolic pmf. Cancellation in that expression grows with `n`, so the error
  reached 1.9e-6 at `n = 10`, and for `n = 6`, 9 and 10 the reported bound was slightly
  too high. The bound is now the unique root of an equivalent equation without cancellation,
  `r J_n(r) = 1/(n(n+1))` with `r = theta/(1 - theta)` and
  `J_n(r) = integral_0^1 s^n/(1 + r s) ds`. The returned bound is accepted by the MFPS
  check of the d/p/q/r functions. `getLogarithmicMFPS(0)` now returns `c(0, 1)` instead of an
  error.

## Bug fixes

* The C++ code no longer sets negative finitized probabilities to 0. This hid invalid
  parameters: for example `dlog(5, 0.4)` returned probabilities summing to 1.10 with no
  warning. Only round-off-sized values are still mapped to 0.
* The sampling tables are now built only when random values are requested, so the
  density functions can be evaluated outside the MFPS when `check_mfps = FALSE`.
* A vector parameter (e.g. `dpois(4, c(0.1, 0.2))`) no longer crashes the argument check.

## Breaking changes

* Invalid input (missing arguments, non-integer `n`, `N`, `k` or `no`, parameters
  outside `[0, 1]`, invalid `val` or logical flags) now stops with an error instead of
  printing a message and returning `NULL`.
* `theta` of the Logarithmic distribution must lie in `(0, 1)`.
* The quantile functions return the largest support value `n` for a probability of
  exactly 1 in every family (previously only `qnegbinom()` did this explicitly).

## Installation

* `configure` now changes to the package root and, on macOS, uses the GMP, CLN and
  GiNaC libraries that match the architecture of the R used for installation
  (including Intel R running under Rosetta).

## Tests

* New tests for the MFPS check, for the removal of the clamping, for small-parameter
  accuracy and for the error handling of invalid input. The existing tests now expect
  errors instead of `NULL`. The suite has 163 tests with 857 expectations.

# finitization 0.1.0

* First CRAN submission.
