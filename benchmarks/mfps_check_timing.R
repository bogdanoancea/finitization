## Timing of the runtime MFPS check (editor point 3, Reviewer 1 major point 7).
##
## Compares every d/p/q/r function with check_mfps = TRUE (default) and
## check_mfps = FALSE, for parameters inside the MFPS. It also reports what
## computing the MFPS bounds with get<Family>MFPS() costs, i.e. what a check
## against the interval would cost per call without a cache.
##
## Run from the package root after installing the package:
##   Rscript benchmarks/mfps_check_timing.R
## Results are written to benchmarks/mfps_check_timing.csv.

set.seed(2026)
suppressPackageStartupMessages({
    library(finitization)
    library(microbenchmark)
})

times <- 200L
no <- 1e5L
cases <- list(
    list(family = "Poisson",           n = 4, par = list(theta = 0.5)),
    list(family = "Poisson",           n = 8, par = list(theta = 0.5)),
    list(family = "Binomial",          n = 4, par = list(p = 0.1, N = 10)),
    list(family = "Binomial",          n = 8, par = list(p = 0.2, N = 10)),
    list(family = "Negative Binomial", n = 4, par = list(q = 0.1, k = 3)),
    list(family = "Negative Binomial", n = 8, par = list(q = 0.05, k = 3)),
    list(family = "Logarithmic",       n = 4, par = list(theta = 0.1)),
    list(family = "Logarithmic",       n = 8, par = list(theta = 0.1))
)

fun_names <- list(
    "Poisson" = c(d = "dpois", p = "ppois", q = "qpois", r = "rpois"),
    "Binomial" = c(d = "dbinom", p = "pbinom", q = "qbinom", r = "rbinom"),
    "Negative Binomial" = c(d = "dnegbinom", p = "pnegbinom", q = "qnegbinom", r = "rnegbinom"),
    "Logarithmic" = c(d = "dlog", p = "plog", q = "qlog", r = "rlog")
)

call_args <- function(kind, cs, check) {
    a <- c(list(n = cs$n), cs$par)
    if (kind == "q") a[[if (cs$family == "Binomial") "prob" else "p"]] <- c(0.1, 0.5, 0.9)
    if (kind == "r") a$no <- no
    a$check_mfps <- check
    a
}

ns <- getNamespace("finitization")
rows <- list()
for (cs in cases) {
    for (kind in c("d", "p", "q", "r")) {
        f <- get(fun_names[[cs$family]][[kind]], envir = ns)
        a_on <- call_args(kind, cs, TRUE)
        a_off <- call_args(kind, cs, FALSE)
        mb <- microbenchmark(on = do.call(f, a_on), off = do.call(f, a_off), times = times)
        s <- summary(mb, unit = "us")
        # On Apple silicon the timings are bimodal (performance vs efficiency cores), which
        # makes the median jump between the two modes; the minimum is the stable estimate.
        rows[[length(rows) + 1L]] <- data.frame(
            family = cs$family, n = cs$n, fun = fun_names[[cs$family]][[kind]],
            min_on_us = s$min[s$expr == "on"], min_off_us = s$min[s$expr == "off"],
            median_on_us = s$median[s$expr == "on"], median_off_us = s$median[s$expr == "off"],
            overhead_pct = 100 * (s$min[s$expr == "on"] - s$min[s$expr == "off"]) / s$min[s$expr == "off"])
    }
}
res <- do.call(rbind, rows)

## Cost of computing the MFPS bounds themselves (cold cache).
clear <- get("clearMFPSCache", envir = ns)
mfps_cost <- function(expr_fun) {
    clear()
    t0 <- proc.time()[["elapsed"]]
    expr_fun()
    proc.time()[["elapsed"]] - t0
}
bounds <- data.frame(
    family = c("Poisson", "Poisson", "Binomial", "Binomial",
               "Negative Binomial", "Negative Binomial", "Logarithmic", "Logarithmic"),
    n = rep(c(4, 8), 4),
    mfps_seconds = c(
        mfps_cost(function() getPoissonMFPS(4)), mfps_cost(function() getPoissonMFPS(8)),
        mfps_cost(function() getBinomialMFPS(4, 10)), mfps_cost(function() getBinomialMFPS(8, 10)),
        mfps_cost(function() getNegativeBinomialMFPS(4, 3)), mfps_cost(function() getNegativeBinomialMFPS(8, 3)),
        mfps_cost(function() getLogarithmicMFPS(4)), mfps_cost(function() getLogarithmicMFPS(8))))
clear()

options(width = 120)
cat("\nTime per call (microseconds), parameters inside the MFPS,", times, "repetitions.\n")
cat("Overhead is computed from the minimum times.\n")
cat("rXXX functions draw", no, "values.\n\n")
print(res, digits = 3, row.names = FALSE)
cat("\nOverhead of the check over all", nrow(res), "cases: median",
    format(median(res$overhead_pct), digits = 2), "%, range",
    format(min(res$overhead_pct), digits = 2), "% to", format(max(res$overhead_pct), digits = 2), "%\n")
cat("\nTime to compute the MFPS bounds once with get<Family>MFPS() (seconds, cold cache):\n\n")
print(bounds, digits = 3, row.names = FALSE)

cat("\n", R.version.string, "|", utils::sessionInfo()$running, "|", Sys.info()[["machine"]], "\n")
out <- merge(res, bounds, by = c("family", "n"))
utils::write.csv(out, file.path("benchmarks", "mfps_check_timing.csv"), row.names = FALSE)
