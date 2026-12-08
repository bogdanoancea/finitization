# finitization (development version)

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

## Bug fixes

* The C++ code no longer sets negative finitized probabilities to 0. This hid invalid
  parameters: for example `dlog(5, 0.4)` returned probabilities summing to 1.10 with no
  warning. Only round-off-sized values are still mapped to 0.
* The sampling tables are now built only when random values are requested, so the
  density functions can be evaluated outside the MFPS when `check_mfps = FALSE`.
* A vector parameter (e.g. `dpois(4, c(0.1, 0.2))`) no longer crashes the argument check.

## Breaking changes

* Invalid input (missing arguments, non-integer `n`, `N`, `k` or `no`, parameters
  outside `[0, 1]`, invalid `val`) now stops with an error instead of printing a
  message and returning `NULL`.
* `theta` of the Logarithmic distribution must lie in `(0, 1)`.
* The quantile functions return the largest support value `n` for a probability of
  exactly 1 in every family (previously only `qnegbinom()` did this explicitly).

# finitization 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
