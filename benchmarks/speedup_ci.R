# speedup_ci.R -- speed of the finitized generators relative to their parents;
# records the machine and saves the results to a CSV file.
#
# It times the finitized generators against their parents (stats::rpois,
# rnbinom, rbinom; extraDistr::rlgser), with R = 50 independent replicates, and
# reports mean times per call of 1e6 draws, 95% t confidence intervals and
# speedups. Nothing is compiled: it only uses the installed packages.
#
# Usage (from a terminal, in this folder):
#   Rscript speedup_ci.R            # full run, about 5-15 minutes
#   Rscript speedup_ci.R quick      # 5 replicates, to check that it works
#
# Before running: close other programs, plug in the laptop, and on Windows
# use the "High performance" (or "Best performance") power plan.
# Output: speedup_ci_<os>_<cpu>.csv in the current folder.

args  <- commandArgs(trailingOnly = TRUE)
quick <- length(args) > 0 && args[1] == "quick"

no      <- 1e6
batches <- 5L
target  <- 0.05
Rrep    <- if (quick) 5L else 50L

stopifnot(requireNamespace("finitization", quietly = TRUE))
have_extraDistr <- requireNamespace("extraDistr", quietly = TRUE)
if (!have_extraDistr) message("extraDistr not installed: the logarithmic row will be NA ",
                              "(install.packages('extraDistr') to include it)")

# ---- machine description (no serial numbers or user names) ----------------
cpu_name <- function() {
  s <- Sys.info()[["sysname"]]
  out <- tryCatch({
    if (s == "Darwin") system("sysctl -n machdep.cpu.brand_string", intern = TRUE)
    else if (s == "Windows") system2("powershell", c("-NoProfile", "-Command",
              "(Get-CimInstance Win32_Processor | Select-Object -First 1).Name"), stdout = TRUE)
    else { x <- readLines("/proc/cpuinfo"); sub(".*: ", "", grep("model name", x, value = TRUE)[1]) }
  }, error = function(e) NA_character_)
  out <- trimws(paste(out, collapse = " "))
  if (!nzchar(out)) NA_character_ else out
}
cpu <- cpu_name()
os  <- paste(Sys.info()[["sysname"]], Sys.info()[["release"]])
cc  <- tryCatch(paste(system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX"),
                              stdout = TRUE), collapse = " "), error = function(e) NA_character_)
ccv <- tryCatch({
  exe <- strsplit(trimws(cc), "[[:space:]]+")[[1]][1]
  v <- suppressWarnings(system2(file.path(R.home("bin"), "R"), c("CMD", exe, "--version"),
                                stdout = TRUE, stderr = TRUE))
  v[nzchar(v)][1]
}, error = function(e) NA_character_)
cc <- paste0(cc, " | ", ccv)
cat("CPU:        ", cpu, "\n")
cat("OS:         ", os, "\n")
cat("R:          ", R.version.string, "\n")
cat("finitization", as.character(packageVersion("finitization")), "\n")
cat("R's C++ compiler (R CMD config CXX):", cc, "\n")
cat("Replicates: ", Rrep, "\n\n")

# ---- timing helpers --------------------------------------------------------
time_one <- function(fun, b = batches, t = target) {
  reps <- 1L
  invisible(fun())  # warm-up
  repeat {
    t0 <- proc.time()[["elapsed"]]
    for (bb in seq_len(b)) for (rr in seq_len(reps)) fun()
    dt <- proc.time()[["elapsed"]] - t0
    if ((dt / b) >= t || reps >= 1e5L) return((dt / b) / reps)
    reps <- reps * 10L
  }
}
time_many <- function(fun, R = Rrep) { v <- numeric(R); for (i in seq_len(R)) v[i] <- time_one(fun); v }
mean_ci <- function(x, level = 0.95) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n < 2) return(c(mean = NA, lo = NA, hi = NA, n = n))
  m <- mean(x); se <- sd(x) / sqrt(n); tc <- qt(1 - (1 - level) / 2, df = n - 1)
  c(mean = m, lo = m - tc * se, hi = m + tc * se, n = n)
}

# ---- parameters -------------------------------------------------------------
pars <- list(
  pois = list(n = 3L, theta = 0.10),
  nbin = list(n = 3L, q = 0.10, k = 5L),
  bin  = list(n = 3L, p = 0.10, N = 10L),
  log  = list(n = 3L, theta = 0.10)
)
fun_fin_pois <- function() finitization::rpois(pars$pois$n, pars$pois$theta, no)
fun_par_pois <- function() stats::rpois(no, lambda = pars$pois$theta)
fun_fin_nbin <- function() finitization::rnegbinom(pars$nbin$n, pars$nbin$q, pars$nbin$k, no)
fun_par_nbin <- function() stats::rnbinom(no, size = pars$nbin$k, prob = 1 - pars$nbin$q)
fun_fin_bin  <- function() finitization::rbinom(pars$bin$n, pars$bin$p, pars$bin$N, no)
fun_par_bin  <- function() stats::rbinom(no, size = pars$bin$N, prob = pars$bin$p)
fun_fin_log  <- function() finitization::rlog(pars$log$n, pars$log$theta, no)
fun_par_log  <- if (have_extraDistr) function() extraDistr::rlgser(no, pars$log$theta) - 1L else NULL

set.seed(1)
runs <- list(
  Poisson     = list(fun_par_pois, fun_fin_pois),
  NegBin      = list(fun_par_nbin, fun_fin_nbin),
  Binomial    = list(fun_par_bin,  fun_fin_bin),
  Logarithmic = list(fun_par_log,  fun_fin_log)
)
rows <- list()
for (fam in names(runs)) {
  cat("Timing", fam, "...\n")
  tfin <- time_many(runs[[fam]][[2]])
  tpar <- if (is.null(runs[[fam]][[1]])) rep(NA_real_, Rrep) else time_many(runs[[fam]][[1]])
  p <- mean_ci(tpar); f <- mean_ci(tfin); s <- mean_ci(tpar / tfin)
  rows[[fam]] <- data.frame(Family = fam,
    Parent_ms = 1e3 * p[["mean"]], Parent_lo = 1e3 * p[["lo"]], Parent_hi = 1e3 * p[["hi"]],
    Fin_ms = 1e3 * f[["mean"]], Fin_lo = 1e3 * f[["lo"]], Fin_hi = 1e3 * f[["hi"]],
    Speedup = s[["mean"]], Speedup_lo = s[["lo"]], Speedup_hi = s[["hi"]], R = s[["n"]])
}
res <- do.call(rbind, rows)
res$CPU <- cpu; res$OS <- os; res$R_version <- R.version$version.string
res$finitization <- as.character(packageVersion("finitization")); res$Compiler <- cc
cat("\nTimes are ms per call of", format(no, big.mark = ","), "draws.\n")
print(res[, 1:11], row.names = FALSE, digits = 4)
tag <- gsub("[^A-Za-z0-9]+", "_", paste(Sys.info()[["sysname"]], cpu))
f <- sprintf("speedup_ci_%s%s.csv", tag, if (quick) "_quick" else "")
write.csv(res, f, row.names = FALSE)
cat("\nSaved", normalizePath(f), "\n")
