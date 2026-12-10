# finitization for Python

A thin Python interface to the R package
[finitization](https://github.com/bogdanoancea/finitization), which implements
moment-preserving finitization of the Poisson, binomial, negative binomial and
logarithmic distributions.

The wrapper calls the R package through [rpy2](https://rpy2.github.io/). It
does no computation of its own, so results are identical to those obtained in
R and there is a single implementation to maintain. Random variates use R's
random number generator, so `set_seed(s)` in Python gives the same draws as
`set.seed(s)` in R.

## Requirements

* R (>= 4.0) with the `finitization` R package installed, e.g.
  `remotes::install_github("bogdanoancea/finitization")`.
* Python >= 3.9, with `rpy2`, `numpy` and `pandas` (installed automatically).

rpy2 finds R through `R_HOME` or the `R` executable on the `PATH`. When
neither is available (for example in programs started from a desktop
launcher, which do not inherit the shell `PATH`), the package looks for R in
the standard installation places and sets `R_HOME` itself. Set `R_HOME` if
you have several R installations or R is installed elsewhere.

## Installation

From the `python/` folder of the package repository:

```bash
pip install .
```

or directly from GitHub:

```bash
pip install "git+https://github.com/bogdanoancea/finitization.git#subdirectory=python"
```

## Usage

```python
import finitization as fin

fin.get_poisson_mfps(4)              # MFPS (lower, upper) as a numpy array
fin.dpois(4, theta=0.5)              # pmf: DataFrame with columns val, prob
fin.ppois(4, theta=0.5, val=[1, 2])  # cdf: DataFrame with columns val, cdf
fin.qpois(4, theta=0.5, p=[0.5, 0.9])
fin.set_seed(123)
fin.rpois(4, theta=0.5, no=10)       # numpy array of integers
print(fin.finitized_poisson_density(4))   # symbolic pmf, as printed by R
```

See [`examples/example.py`](examples/example.py) for a complete example.

## Functions

| Family | pmf | cdf | quantile | random | MFPS | symbolic pmf |
|---|---|---|---|---|---|---|
| Poisson | `dpois(n, theta)` | `ppois` | `qpois(n, theta, p)` | `rpois(n, theta, no)` | `get_poisson_mfps(n)` | `finitized_poisson_density(n)` |
| Binomial | `dbinom(n, p, N)` | `pbinom` | `qbinom(n, p, N, prob)` | `rbinom(n, p, N, no)` | `get_binomial_mfps(n, N)` | `finitized_binomial_density(n, N)` |
| Negative binomial | `dnegbinom(n, q, k)` | `pnegbinom` | `qnegbinom(n, q, k, p)` | `rnegbinom(n, q, k, no)` | `get_negative_binomial_mfps(n, k)` | `finitized_negative_binomial_density(n, k)` |
| Logarithmic | `dlog(n, theta)` | `plog` | `qlog(n, theta, p)` | `rlog(n, theta, no)` | `get_logarithmic_mfps(n)` | `finitized_logarithmic_density(n)` |

Function and argument names follow the R package, with dots replaced by
underscores (`lower.tail` becomes `lower_tail`, `log.p` becomes `log_p`). The
R names of the MFPS and printing functions (`getPoissonMFPS`,
`printFinitizedPoissonDensity`, ...) are available as aliases. The optional
arguments `val`, `log`, `lower_tail`, `log_p` and `check_mfps` behave as in R;
see the R documentation (`?finitization::dpois`) for details.

Errors raised by R (for example a parameter outside the MFPS) become
`finitization.FinitizationError` exceptions with the R message, and R
warnings become Python `RuntimeWarning`s.

## MATLAB

The module `finitization.matlab_bridge` is the entry point used by the MATLAB
interface in [`../matlab`](../matlab/README.md); it only repackages results in
types MATLAB converts directly.

## Tests

```bash
pip install ".[test]"
pytest tests
```

The tests check that every function returns exactly what the R package
returns, including identical random draws for the same seed.
