# Sensitivity of the branching alias loop to the block (unroll) factor B, for one compiler.
#
# Usage, from this folder:   Rscript block_factor.R <label>     e.g.  Rscript block_factor.R gcc
# To compare compilers, set CXX17 (and CXX) in ~/.R/Makevars before each run and use the compiler's
# name as the label. Needs Rcpp, microbenchmark, finitization and a C++ compiler. It takes a few
# minutes and writes block_factor_branching_<label>.csv.
#
# cpp/unroll_bench.cpp contains a copy of the package's alias sampling loop in its earlier, branching
# form, instantiated for B = 1, 2, 4, 8, 16, 32 and otherwise identical. All
# variants produce exactly the same draws (checked below). Each timing is 10^6 draws from the
# finitized Poisson(theta = 0.5) of order n, K = n + 1 support points; the median of 25 runs,
# in random order, is reported. "unif" is the cost of 10^6 calls to unif_rand() alone.
# The code is compiled with R's default C++ compiler and flags (see R CMD config CXXFLAGS).
args <- commandArgs(TRUE)
label <- if (length(args)) args[1] else Sys.info()[["sysname"]]
suppressPackageStartupMessages({library(Rcpp); library(microbenchmark); library(finitization)})
sourceCpp("cpp/unroll_bench.cpp", rebuild = TRUE)
no <- 1e6L; times <- 25L
res <- list()
for (n in c(3L, 8L, 10L, 16L, 32L)) {
    pmf <- finitization::dpois(n, 0.5)$prob
    tb <- alias_tables(pmf)
    set.seed(7); ref <- alias_un1(1000L, tb$prob, tb$alias)
    for (u in c(2, 4, 8, 16, 32)) {
        set.seed(7)
        stopifnot(identical(ref, get(paste0("alias_un", u))(1000L, tb$prob, tb$alias)))
    }
    mb <- microbenchmark(
        un1 = alias_un1(no, tb$prob, tb$alias), un2 = alias_un2(no, tb$prob, tb$alias),
        un4 = alias_un4(no, tb$prob, tb$alias), un8 = alias_un8(no, tb$prob, tb$alias),
        un16 = alias_un16(no, tb$prob, tb$alias), un32 = alias_un32(no, tb$prob, tb$alias),
        unif = unif_only(no), times = times, control = list(order = "random"))
    s <- summary(mb, unit = "ms")
    res[[length(res) + 1]] <- data.frame(compiler = label, K = n + 1L, expr = s$expr,
                                         median_ms = s$median, min_ms = s$min)
}
out <- do.call(rbind, res)
w <- reshape(out[, c("K", "expr", "median_ms")], idvar = "K", timevar = "expr", direction = "wide")
names(w) <- sub("median_ms.", "", names(w))
print(w, row.names = FALSE, digits = 4)
out$platform <- paste(R.version.string, Sys.info()[["sysname"]], Sys.info()[["machine"]])
out$cxx <- tryCatch(system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX"), stdout = TRUE)[1],
                    error = function(e) NA_character_)
write.csv(out, sprintf("block_factor_branching_%s.csv", label), row.names = FALSE)
cat("Wrote", sprintf("block_factor_branching_%s.csv", label), "\n")
