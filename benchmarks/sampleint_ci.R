# sampleint_ci.R -- compares, for each family, three ways of drawing 1e6 variates:
#   parent    : the generator of the unbounded parent distribution
#               (stats::rpois, rbinom, rnbinom; extraDistr::rlgser)
#   sample.int: base R's sample.int() with the finitized pmf as 'prob'
#   finitized : the finitization package generator (rpois, rbinom, ...)
# The last two draw from the same finitized distribution, so their ratio
# isolates the speed of the package's sampler from the effect of the bounded
# support. Same protocol and parameters as speedup_ci.R (n = 3, R = 50).
#
# For a support of 4 points sample.int() does not use the alias method: R uses
# Walker's alias method only when more than 200 probabilities exceed 0.1/K, and
# otherwise sorts the probabilities in decreasing order and searches the
# cumulative sums sequentially (one uniform per draw).
#
# Needs finitization 0.2.0 (and extraDistr for the logarithmic row).
# Usage (from a terminal, in this folder):
#   Rscript sampleint_ci.R          # full run, about 5-15 minutes
#   Rscript sampleint_ci.R quick    # 5 replicates, to check that it works
# Output: sampleint_ci_<os>_<cpu>.csv in the current folder.

args  <- commandArgs(trailingOnly = TRUE)
quick <- length(args) > 0 && args[1] == "quick"
no <- 1e6; batches <- 5L; target <- 0.05; Rrep <- if (quick) 5L else 50L

stopifnot(requireNamespace("finitization", quietly = TRUE))
if (packageVersion("finitization") < "0.2.0") stop("finitization 0.2.0 or later is needed")
have_extraDistr <- requireNamespace("extraDistr", quietly = TRUE)

cpu_name <- function() {
  s <- Sys.info()[["sysname"]]
  out <- tryCatch({
    if (s == "Darwin") system("sysctl -n machdep.cpu.brand_string", intern = TRUE)
    else if (s == "Windows") {
      v <- system2("powershell", c("-NoProfile", "-Command",
                   "(Get-CimInstance Win32_Processor).Name"), stdout = TRUE)
      v[nzchar(trimws(v))][1]
    } else {
      l <- grep("model name", readLines("/proc/cpuinfo"), value = TRUE)[1]
      sub(".*:\\s*", "", l)
    }
  }, error = function(e) "")
  if (length(out) == 0 || !nzchar(out)) NA_character_ else trimws(out[1])
}
cpu <- cpu_name(); os <- paste(Sys.info()[["sysname"]], Sys.info()[["release"]])
cat("CPU:", cpu, "\nOS: ", os, "\n", R.version.string, "\nfinitization",
    as.character(packageVersion("finitization")), "\nReplicates:", Rrep, "\n\n")

time_one <- function(fun, b = batches, t = target) {
  reps <- 1L
  invisible(fun())
  repeat {
    t0 <- proc.time()[["elapsed"]]
    for (bb in seq_len(b)) for (rr in seq_len(reps)) fun()
    dt <- proc.time()[["elapsed"]] - t0
    if ((dt / b) >= t || reps >= 1e5L) return((dt / b) / reps)
    reps <- reps * 10L
  }
}
mean_ci <- function(x, level = 0.95) {
  x <- x[is.finite(x)]; n <- length(x); m <- mean(x)
  se <- sd(x) / sqrt(n); tc <- qt(1 - (1 - level) / 2, n - 1)
  c(mean = m, lo = m - tc * se, hi = m + tc * se)
}

pm <- list(
  Poisson     = finitization::dpois(3L, 0.10)$prob,
  NegBin      = finitization::dnegbinom(3L, 0.10, 5L)$prob,
  Binomial    = finitization::dbinom(3L, 0.10, 10L)$prob,
  Logarithmic = finitization::dlog(3L, 0.10)$prob)
si <- function(p) function() sample.int(length(p), no, replace = TRUE, prob = p) - 1L
gens <- list(
  Poisson = list(parent = function() stats::rpois(no, lambda = 0.10),
                 sample.int = si(pm$Poisson),
                 finitized = function() finitization::rpois(3L, 0.10, no)),
  NegBin = list(parent = function() stats::rnbinom(no, size = 5L, prob = 0.90),
                sample.int = si(pm$NegBin),
                finitized = function() finitization::rnegbinom(3L, 0.10, 5L, no)),
  Binomial = list(parent = function() stats::rbinom(no, size = 10L, prob = 0.10),
                  sample.int = si(pm$Binomial),
                  finitized = function() finitization::rbinom(3L, 0.10, 10L, no)),
  Logarithmic = list(parent = if (have_extraDistr) function() extraDistr::rlgser(no, 0.10) - 1L else NULL,
                     sample.int = si(pm$Logarithmic),
                     finitized = function() finitization::rlog(3L, 0.10, no)))

# sanity check: sample.int and the package draw from the same distribution
set.seed(1)
for (f in names(gens)) {
  a <- tabulate(gens[[f]]$sample.int() + 1L, 4) / no
  b <- tabulate(gens[[f]]$finitized() + 1L, 4) / no
  if (max(abs(a - b)) > 0.005) warning(f, ": sample.int and finitized frequencies differ")
}

res <- list()
for (f in names(gens)) {
  # interleave the three generators in every replicate
  tt <- matrix(NA_real_, Rrep, 3, dimnames = list(NULL, c("parent", "sample.int", "finitized")))
  for (r in seq_len(Rrep)) for (g in colnames(tt))
    if (!is.null(gens[[f]][[g]])) tt[r, g] <- time_one(gens[[f]][[g]])
  row <- function(what, x) { ci <- mean_ci(x); data.frame(family = f, what = what,
           mean = ci[["mean"]], lo = ci[["lo"]], hi = ci[["hi"]]) }
  res[[f]] <- rbind(
    row("ms_parent", 1000 * tt[, "parent"]),
    row("ms_sample.int", 1000 * tt[, "sample.int"]),
    row("ms_finitized", 1000 * tt[, "finitized"]),
    row("speedup_parent/finitized", tt[, "parent"] / tt[, "finitized"]),
    row("speedup_sample.int/finitized", tt[, "sample.int"] / tt[, "finitized"]),
    row("speedup_parent/sample.int", tt[, "parent"] / tt[, "sample.int"]))
  print(res[[f]], digits = 3, row.names = FALSE); flush.console()
}
out <- do.call(rbind, res)
out$cpu <- cpu; out$os <- os; out$R <- R.version.string
out$finitization <- as.character(packageVersion("finitization")); out$replicates <- Rrep
fn <- paste0("sampleint_ci_", gsub("[^A-Za-z0-9]+", "_", paste(Sys.info()[["sysname"]], cpu)), ".csv")
write.csv(out, fn, row.names = FALSE)
cat("\nSaved", fn, "\n")
