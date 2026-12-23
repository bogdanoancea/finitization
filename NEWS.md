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

## Faster random generation

* The alias step of the sampler (now used on every platform; before, on macOS only for
  n >= 8) no longer branches on the alias comparison: the result is read from a small table
  indexed by the comparison. For skewed pmfs, such as the Poisson with a small parameter, that
  branch was mispredicted on a large share of draws, so the sampler was 2.5 to 3 times slower
  than for flat pmfs. The draws are bit-identical to those of earlier builds for the same seed; only
  the speed changes (on an Apple M2, `rpois(3, 0.1, 1e6)` on the alias path: 10.3 to 3.7 ns per
  draw; `rpois(9, 0.8, 1e6)` on macOS: 9.6 to 3.7 ns per draw).
* The small-support CDF ladder that macOS builds used for n <= 7 has been removed: with the
  branchless alias step the alias sampler is as fast or faster on every Mac tested (by 1% on an
  Intel Core i7-6820HQ, 5% on an Apple M1 Max and 23% on an Apple M5, for `rpois(3, 0.1, 1e6)`).
  All platforms now use the same sampler and give the same draws for the same seed. On macOS,
  the draws for n <= 7 therefore differ from those of earlier builds (the distribution is the
  same).
* The block factor of the alias sampler (16 so far, fixed) can now be chosen with
  `options(finitization.block = B)`, for `B` in 1, 2, 4, 8, 16 or 32; the default remains 16.
  It only affects the speed: the draws are the same for every block factor. The fastest value
  depends on the processor and compiler (16 was within 5% of the fastest on six of
  the seven machines tested and within 8% on an Intel Mac). The new function
  `tuneBlockFactor()` times the candidates on the current machine and reports the fastest
  one. To make the draws independent of the block factor, the last `no %% 16` draws of a
  call now round the fractional part to single precision like all the others; in rare cases
  this changes one of those draws compared with earlier builds.
* The r functions no longer allocate and zero-fill a second vector of length `no`.
* The finitized pmf is cached per (family, n, parameter values) for the session, so repeated
  calls with the same parameters skip the symbolic computation (about 0.1 ms per call for the
  Poisson, about 0.8 ms for the Logarithmic). A call such as `rpois(3, 0.1, 100)` now takes
  about 15 microseconds instead of 100, and `rlog(3, 0.2, 100)` about 15 instead of 860. The
  cached values are the ones computed before, so results are unchanged. The d/p/q functions use
  the same cache.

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

* Windows is supported outside CRAN: the package can be installed on Windows from
  r-universe binaries or from source with Rtools, where `configure.win` uses GMP, CLN and
  GiNaC from the toolchain or downloads a prebuilt bundle. DESCRIPTION no longer declares
  `OS_type: unix`, and `configure.win` no longer stops under `R CMD check`. Only the
  tarball submitted to CRAN, built with the new `tools/build-cran.R`, declares
  `OS_type: unix`, because CRAN's Windows machines lack CLN and GiNaC.
* `configure` now changes to the package root and, on macOS, uses the GMP, CLN and
  GiNaC libraries that match the architecture of the R used for installation
  (including Intel R running under Rosetta).
* On Linux, `configure` no longer requires pkg-config files for all three libraries. A
  library without one (GMP before 6.2.0 has no `gmp.pc`, and the environment modules of
  HPC clusters may not set `PKG_CONFIG_PATH`) is looked up through `<LIB>_ROOT`,
  `EBROOT<LIB>`, `LIBRARY_PATH` and `LD_LIBRARY_PATH` and the compiler's default paths, and
  is used only if a C++17 test program compiles and links. `config.log` records the details.

## Packaging

* The spare-parts vignette now reads the car-parts demand data from
  `inst/extdata/carparts.csv`, shipped with the package, instead of the package
  `expsmooth`, which has been archived on CRAN and is no longer in Suggests. With an
  archived package in Suggests, r-universe installed all the dependencies from an old
  CRAN snapshot that no longer builds on R >= 4.6, so the binary builds failed. The file
  holds the 2,121 series the vignette uses; the vignette's results are unchanged.
* Because the data come from `expsmooth` (GPL-3), the license is now GPL-3 (was
  GPL (>= 2)).
* Windows builds now request C++17, as the other platforms already did (was C++14,
  which `R CMD check` reported in a NOTE).
* The r-universe builds now use current CRAN: the CRAN snapshot pin
  (`cran_version: 2025-01-15`) was removed from the r-universe configuration, because
  that snapshot's Rcpp no longer compiles on R >= 4.6.
* On r-universe's macOS builders (detected by the `MY_UNIVERSE` environment variable),
  `configure` now uses the prebuilt static GMP/CLN/GiNaC bundles when no system
  libraries are found, also during check installs. The R-oldrel builders have GMP but
  not GiNaC or CLN. Everywhere else nothing changes: CRAN and `R CMD check` installs
  never download, and other installs download only with `FINITIZATION_ALLOW_DOWNLOAD=1`.
* The macOS bundles are now version v1.0.1 of `finitization-macoslibs`: GMP 6.3.0,
  CLN 1.3.7 and GiNaC 1.8.10 for arm64 and x86_64, built for macOS 12.0 or later
  (the arm64 bundle of v1.0.0 was built for macOS 26). `configure` links them with
  `-mmacosx-version-min=12.0` on both architectures. `tools/build-macoslibs.sh`
  rebuilds them.
* Windows ARM64 is supported. `configure.win` detects an aarch64 R, uses the clang
  toolchain of Rtools45 for aarch64 and downloads
  `finitization-aarch64-gmp+cln+ginac-static.zip` (static GMP 6.3.0, CLN 1.3.7,
  GiNaC 1.8.10) from `finitization-winlibs`; the package is linked with R's own
  clang++ there. `tools/build-winlibs.sh` builds this bundle, and the workflow
  `.github/workflows/winlibs-arm64.yml` builds it on GitHub's Windows ARM runner,
  installs the package against it and runs the tests.

## Tests

* New tests for the MFPS check, for the removal of the clamping, for small-parameter
  accuracy and for the error handling of invalid input. The existing tests now expect
  errors instead of `NULL`. The suite has 163 tests with 857 expectations.

# finitization 0.1.0

* First CRAN submission.
