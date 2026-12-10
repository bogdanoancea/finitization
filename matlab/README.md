# finitization for MATLAB

A thin MATLAB interface to the R package
[finitization](https://github.com/bogdanoancea/finitization). The MATLAB
functions call the [Python interface](../python/README.md) through MATLAB's
built-in Python support (`py.`), and the Python interface calls the R package
through rpy2. Nothing is computed in MATLAB or Python, so results are
identical to those obtained in R and there is a single implementation to
maintain.

    MATLAB  --py.-->  Python package finitization  --rpy2-->  R package finitization

## Requirements

* MATLAB R2020b or later (no toolbox needed).
* A Python version supported by your MATLAB release (see MathWorks'
  "Versions of Python Compatible with MATLAB Products by Release").
* R (>= 4.0) with the R package `finitization` installed.
* The Python package `finitization` installed in that Python:

  ```bash
  pip install "git+https://github.com/bogdanoancea/finitization.git#subdirectory=python"
  ```

## Setup

Tell MATLAB which Python to use (once; MATLAB remembers it) and add the
`matlab/` folder of the repository to the path:

```matlab
pyenv('Version', '/path/to/python3', 'ExecutionMode', 'OutOfProcess');
addpath('/path/to/finitization/matlab');
```

`ExecutionMode = 'OutOfProcess'` runs Python, and therefore R, in a separate
process. It is recommended because R and MATLAB then cannot clash over shared
libraries; if R needs restarting, call `terminate(pyenv)`.

`pyenv` needs the full path to the Python executable (MATLAB does not expand
`~`). To find it, run `python3 -c "import sys; print(sys.executable)"` in a
terminal, using the Python where you installed the package.

### Finding R

MATLAB started from the Dock or Start menu does not see the terminal's
`PATH`, so it may not find the `R` executable. The Python package then looks
for R in the standard places (the CRAN installer and Homebrew on macOS,
`/usr/lib/R` and similar on Linux, the registry and `Program Files` on
Windows) and sets `R_HOME` itself. If R is installed somewhere else, set
`R_HOME` before the first call, for example

```matlab
setenv('R_HOME', '/Library/Frameworks/R.framework/Resources');   % macOS, CRAN R
```

The value is what `R RHOME` prints in a terminal. With
`ExecutionMode = 'OutOfProcess'`, call `terminate(pyenv)` after changing it.

## Usage

The functions live in the `finitization` namespace:

```matlab
b   = finitization.get_poisson_mfps(4)          % [lower; upper]
pmf = finitization.dpois(4, 0.5)                % table with variables val, prob
cdf = finitization.ppois(4, 0.5, 'val', [1 2])  % table with variables val, cdf
q   = finitization.qpois(4, 0.5, [0.5 0.9])     % column vector
finitization.set_seed(123);
x   = finitization.rpois(4, 0.5, 10)            % same draws as set.seed(123) in R
finitization.printFinitizedPoissonDensity(4)    % symbolic pmf, as printed by R
```

`import finitization.*` lets you drop the prefix. See
[`examples/example.m`](examples/example.m) for a complete example.

## Functions

| Family | pmf | cdf | quantile | random | MFPS | symbolic pmf |
|---|---|---|---|---|---|---|
| Poisson | `dpois(n, theta)` | `ppois` | `qpois(n, theta, p)` | `rpois(n, theta, no)` | `get_poisson_mfps(n)` | `finitized_poisson_density(n)` |
| Binomial | `dbinom(n, p, N)` | `pbinom` | `qbinom(n, p, N, prob)` | `rbinom(n, p, N, no)` | `get_binomial_mfps(n, N)` | `finitized_binomial_density(n, N)` |
| Negative binomial | `dnegbinom(n, q, k)` | `pnegbinom` | `qnegbinom(n, q, k, p)` | `rnegbinom(n, q, k, no)` | `get_negative_binomial_mfps(n, k)` | `finitized_negative_binomial_density(n, k)` |
| Logarithmic | `dlog(n, theta)` | `plog` | `qlog(n, theta, p)` | `rlog(n, theta, no)` | `get_logarithmic_mfps(n)` | `finitized_logarithmic_density(n)` |

Names are those of the R and Python packages. The R names of the MFPS and
printing functions (`getPoissonMFPS`, `printFinitizedPoissonDensity`, ...)
are available too. Optional arguments are name-value pairs with the R names,
written with an underscore or a dot: `'val'`, `'log'`, `'lower_tail'`
(or `'lower.tail'`), `'log_p'`, `'check_mfps'`, `'latex'`.

* pmf and cdf functions return MATLAB tables (the R functions return data
  frames); quantile, random and MFPS functions return double column vectors;
  the symbolic densities return a char vector.
* Random draws use R's generator: `finitization.set_seed(s)` reproduces
  `set.seed(s)` in R. MATLAB's `rng` does not affect them.
* R errors become MATLAB errors with identifier `finitization:RError` and the
  R message; R warnings become MATLAB warnings with identifier
  `finitization:RWarning`.

## Tests

From the `matlab/` folder:

```matlab
results = runtests('tests/test_finitization.m')
```

The reference values in the tests were computed with the R package. The
tests pass with MATLAB R2026b and Python 3.11 on macOS (Apple silicon), in
both the `InProcess` and `OutOfProcess` execution modes.
