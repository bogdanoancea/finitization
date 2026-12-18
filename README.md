# finitization

<!-- badges: start -->
[![](https://github.com/bogdanoancea/finitization/actions/workflows/R-CMD-check.yml/badge.svg)](https://github.com/bogdanoancea/finitization/actions/workflows/R-CMD-check.yml)
[![finitization build status](https://bogdanoancea.r-universe.dev/badges/finitization)](https://bogdanoancea.r-universe.dev/finitization)
[![R-universe](https://bogdanoancea.r-universe.dev/badges/latest)](https://bogdanoancea.r-universe.dev)
[![License: GPL v3](https://img.shields.io/badge/license-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![R ≥ 4.2](https://img.shields.io/badge/R-%3E%3D%204.2-276DC3?logo=r&logoColor=white)](https://cran.r-project.org/)
[![Docs](https://img.shields.io/badge/docs-online-success)](https://bogdanoancea.r-universe.dev/finitization/doc)

<!-- badges: end -->

The goal of this package is to implement the concept of probability distribution 
finitization.

## Title

Moment-Preserving Finitization for Power-Series Distributions

## Description

The **finitization** package implements  the finitization of discrete 
probability distributions, a technique that approximates a distribution by 
preserving a finite number of moments. These finitized distributions enable 
faster random variate generation than inverse transform sampling and are 
useful in simulation and statistical modeling.
Symbolic computation is performed using the GiNaC library together with
CLN and GMP for multiprecision arithmetic.
The package requires compilation and links against external symbolic and
multiprecision libraries.

## Installation

### CRAN (Linux / macOS)

Required system libraries must be installed prior to installation.

Debian / Ubuntu:

    sudo apt-get update
    sudo apt-get install -y libgmp-dev libcln-dev libginac-dev pkg-config

macOS (Homebrew):

    brew install gmp cln ginac pkg-config

Then install from CRAN:

    install.packages("finitization")

### Windows

The CRAN version is for Linux and macOS only, because CRAN's Windows build
machines do not have the CLN and GiNaC libraries. On Windows, install the
binary package from r-universe:

    install.packages("finitization",
                     repos = c("https://bogdanoancea.r-universe.dev",
                               "https://cloud.r-project.org"))

or install from source, which needs the
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) version that matches
your R:

    install.packages("remotes")
    remotes::install_github("bogdanoancea/finitization")

During a source install, `configure.win` first looks for GMP, CLN and GiNaC in
the Rtools toolchain with pkg-config. If they are not there, it downloads a
prebuilt static bundle for that toolchain from
[finitization-winlibs](https://github.com/bogdanoancea/finitization-winlibs/releases).
[`tools/build-winlibs.sh`](tools/build-winlibs.sh) shows how that bundle is
built, and can also build the libraries and install them into Rtools.

Detailed installation notes for Linux, macOS and Windows are in
[`inst/INSTALL.md`](inst/INSTALL.md).

## System Requirements

-   GMP
-   CLN
-   GiNaC
-   pkg-config
-   make
-   C++17-compatible compiler


##  Building the Package from source

Once dependencies are installed, you can build and install the package from source:

    git clone https://github.com/bogdanoancea/finitization.git
    cd finitization
    R CMD build .
    R CMD INSTALL finitization_0.2.0.tar.gz

Or use `devtools`:

    install.packages("devtools")
    devtools::install_github("bogdanoancea/finitization")

##  Testing

To run tests:

    library(testthat)
    testthat::test_package("finitization")

## Example

    library(finitization)

    dpois(4, 0.5, c(0,1,3))
    dpois(4, 0.5, c(0,1,3), log = TRUE)

## Python interface

A thin Python wrapper in [`python/`](python/) calls this R package through
rpy2, so Python users get the same functions and identical results without a
second implementation:

    import finitization as fin
    fin.dpois(4, theta=0.5, val=[0, 1, 3])

See [`python/README.md`](python/README.md) for installation and the full
list of functions.

## MATLAB interface

The [`matlab/`](matlab/) folder provides the same functions in MATLAB
(`finitization.dpois(4, 0.5)`, ...). They call the Python interface through
MATLAB's built-in Python support, so here too every result comes from this R
package. See [`matlab/README.md`](matlab/README.md) for setup.

## Note to CRAN Reviewers

This package depends on the external libraries GMP, CLN, and GiNaC for
symbolic differentiation and formal Taylor series expansion. These
libraries are required at compile time and are available on standard
Linux and macOS systems via system package managers.

CRAN Windows builders do not provide CLN or GiNaC. For this reason, the
tarball submitted to CRAN declares `OS_type: unix` in DESCRIPTION and is
intended for CRAN builds on Linux and macOS only. That tarball is built with
`tools/build-cran.R`, which adds the field. The sources on GitHub do not
declare it, so that Windows users can install from r-universe or from source
(see "Windows" above and [`inst/INSTALL.md`](inst/INSTALL.md)).

## License

GPL-3. The package includes data from the `expsmooth` package (GPL-3); see
[`inst/extdata/README.md`](inst/extdata/README.md).

## 🔗 Useful Links
- GMP: https://gmplib.org/
- CLN: https://www.ginac.de/CLN/
- GiNaC: https://www.ginac.de/Download.html

## Bug Reports

https://github.com/bogdanoancea/finitization/issues

Maintainer: Bogdan Oancea <bogdan.oancea@gmail.com>
