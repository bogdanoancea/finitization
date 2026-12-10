# INSTALLATION GUIDE

This document provides full build instructions for source installations
and non-CRAN environments.

The package requires:

-   GMP (GNU Multiple Precision Arithmetic Library)
-   CLN (Class Library for Numbers)
-   GiNaC (symbolic C++ library)
-   pkg-config
-   C++17-compatible compiler

  -------------------------
  Linux (Debian / Ubuntu)
  -------------------------

    sudo apt-get update
    sudo apt-get install -y libgmp-dev libcln-dev libginac-dev pkg-config

Build and install:

    R CMD build finitization
    R CMD INSTALL finitization_*.tar.gz

  ------------------
  macOS (Homebrew)
  ------------------

    brew install gmp cln ginac pkg-config

If needed:

    export PATH="/opt/homebrew/bin:$PATH"
    export PKG_CONFIG_PATH="/opt/homebrew/lib/pkgconfig:$PKG_CONFIG_PATH"

Build as usual:

    R CMD build finitization
    R CMD INSTALL finitization_*.tar.gz

  -----------------------------------------------
  Windows (source build -- outside CRAN)
  -----------------------------------------------

CRAN Windows builders do not provide CLN or GiNaC, and the package is not
built for Windows on CRAN. Source builds on Windows need Rtools (UCRT
toolchain) and nothing else:

    R CMD build finitization
    R CMD INSTALL finitization_*.tar.gz

At install time configure.win first looks for GMP, CLN and GiNaC with
pkg-config in the active toolchain. If they are not found, it downloads a
prebuilt static bundle (GMP 6.3.0, CLN 1.3.7, GiNaC 1.8.9) for that
toolchain from

    https://github.com/bogdanoancea/finitization-winlibs/releases

and links against it. No manual compilation is needed.

To build the libraries yourself -- to reproduce or update the bundle, or to
install them into the toolchain so that pkg-config finds them -- run the
script tools/build-winlibs.sh (in the GitHub repository) from an MSYS2 shell
of Rtools or a stand-alone MSYS2 UCRT64 shell:

    bash tools/build-winlibs.sh                          # build and pack a bundle
    INSTALL_TO_TOOLCHAIN=1 bash tools/build-winlibs.sh   # also install it

The script uses the GMP that ships with Rtools, downloads the CLN (1.3.7)
and GiNaC (1.8.10, the current release) sources, builds static libraries
with the toolchain's gcc, records SHA-256 checksums, and writes
finitization-<toolchain>-gmp+cln+ginac-static.zip in the layout that
configure.win expects. See the header of the script for its requirements.

------------------------------------------------------------------------

Development installation:

    devtools::install_github("bogdanoancea/finitization")
