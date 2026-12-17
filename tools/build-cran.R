#!/usr/bin/env Rscript
# Build the source tarball that is submitted to CRAN.
#
# The sources on GitHub (and so on r-universe) do not declare OS_type, so that Windows
# users can install the package from r-universe binaries or from source with Rtools
# (configure.win finds, builds or downloads GMP, CLN and GiNaC). CRAN's Windows machines
# have no CLN or GiNaC, so the tarball submitted to CRAN declares `OS_type: unix`.
#
# This script runs `R CMD build` and then adds `OS_type: unix` to the DESCRIPTION file
# inside the tarball. The working tree is not changed.
#
# Usage, from the package root:
#   Rscript tools/build-cran.R [extra arguments for R CMD build]
# then check the result with
#   R CMD check --as-cran finitization_<version>.tar.gz

args <- commandArgs(trailingOnly = TRUE)

if (!file.exists("DESCRIPTION") || !file.exists("configure.win"))
  stop("run this script from the root of the finitization package", call. = FALSE)

pkg_dir <- normalizePath(".")
desc <- read.dcf("DESCRIPTION", fields = c("Package", "Version"))
pkg <- desc[1, "Package"]
tarball <- sprintf("%s_%s.tar.gz", pkg, desc[1, "Version"])

# 1) Build the tarball as usual (vignettes, .Rbuildignore, ...).
unlink(tarball)
status <- system2(file.path(R.home("bin"), "R"),
                  c("CMD", "build", args, shQuote(pkg_dir)))
if (!identical(status, 0L) || !file.exists(tarball))
  stop("R CMD build failed", call. = FALSE)

# 2) Unpack it, add OS_type: unix to DESCRIPTION, and pack it again. R's internal tar
#    keeps the file modes (configure must stay executable) and, unlike the macOS
#    system tar, writes no extended attributes that R CMD check would complain about.
tmp <- tempfile("build-cran-")
dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
utils::untar(tarball, exdir = tmp, tar = "internal")

dfile <- file.path(tmp, pkg, "DESCRIPTION")
lines <- readLines(dfile, encoding = "UTF-8")
lines <- lines[!grepl("^OS_type:", lines)]
lines <- c(lines, "OS_type: unix")
writeLines(lines, dfile, useBytes = TRUE)

old <- setwd(tmp)
out <- file.path(tmp, tarball)
utils::tar(out, files = pkg, compression = "gzip", tar = "internal")
setwd(old)
if (!file.copy(out, tarball, overwrite = TRUE))
  stop("could not write ", tarball, call. = FALSE)

# 3) Confirm.
chk <- tempfile("build-cran-chk-")
utils::untar(tarball, files = file.path(pkg, "DESCRIPTION"), exdir = chk, tar = "internal")
os <- read.dcf(file.path(chk, pkg, "DESCRIPTION"), fields = "OS_type")[1, 1]
unlink(chk, recursive = TRUE)
if (!identical(unname(os), "unix"))
  stop("OS_type: unix is missing from the DESCRIPTION in ", tarball, call. = FALSE)
message("Built ", tarball, " for CRAN (OS_type: unix). DESCRIPTION in the working tree is unchanged.")
