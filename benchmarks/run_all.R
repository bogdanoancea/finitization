# Runs all the performance benchmarks of the finitization package on one machine:
#   speedups: stats/extraDistr parent vs finitized generators, n = 3, 1e6 draws per call,
#       5 batches of ~0.05 s, R = 50 replicates, 95% t CIs; also the same with a copy of the
#       earlier, branching form of the alias loop;
#   random vs sequential loads, branch penalty, cost of unif_rand, std::poisson vs std::uniform,
#   R::rpois vs xorshift32, block (unroll) factor of the alias sampler.
#
# Usage, from this folder:   Rscript run_all.R <label>        e.g.  Rscript run_all.R m5
#                            Rscript run_all.R <label> quick  (a 2-minute test run)
# Everything goes to results_<label>/ (and results_<label>.zip if a zip tool is found).
# Needs: finitization installed, a C++ compiler for Rcpp
# (Xcode command line tools on macOS, Rtools on Windows). Rcpp, microbenchmark and
# extraDistr are installed from CRAN if missing.

# From RGui/RStudio: setwd() to this folder, set RUN_ARGS <- "mylabel", then source("run_all.R")
args  <- if (exists("RUN_ARGS")) RUN_ARGS else commandArgs(TRUE)
label <- if (length(args) >= 1) args[1] else Sys.info()[["nodename"]]
quick <- "quick" %in% args[-1]
# Rerunning with the same label resumes: steps whose CSV already exists are skipped, and a step
# that crashed R (e.g. a segmentation fault) in the previous run is skipped automatically.
# Steps can also be skipped by hand: Rscript run_all.R <label> skip=xorshift,memory   (keys: compile, pkg,
# branching, pair, unif, stdpois, xorshift, branch, memory, block, block_pair, block_pkg).
skips <- unlist(strsplit(sub("^skip=", "", grep("^skip=", args, value = TRUE)), ","))
here  <- getwd()
if (!file.exists(file.path(here, "cpp", "unroll_bench.cpp")))
    stop("Run this script from the folder that contains run_all.R and the cpp/ folder.")
out_dir <- file.path(here, paste0("results_", label))
dir.create(out_dir, showWarnings = FALSE)
log_file <- file.path(out_dir, "log.txt")
say <- function(...) {
    msg <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", paste0(...))
    cat(msg, "\n"); cat(msg, "\n", file = log_file, append = TRUE)
}
wcsv <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE)
step <- function(name, expr, key = name, out = NULL) {   # a failing step is logged and the others still run
    say("=== ", name, "  [", key, "]")
    marker <- file.path(out_dir, paste0("RUNNING_", key))
    if (key %in% skips) { say("    skipped (skip= on the command line)"); return(invisible()) }
    if (file.exists(marker)) {
        say("    skipped: R crashed during this step in the previous run"); return(invisible()) }
    if (!quick && !is.null(out) && file.exists(file.path(out_dir, out))) {
        say("    skipped: ", out, " already exists"); return(invisible()) }
    writeLines(format(Sys.time()), marker); flush.console()
    t0 <- proc.time()[["elapsed"]]
    r <- tryCatch({ force(expr); "ok" }, error = function(e) { say("FAILED: ", conditionMessage(e)); "failed" })
    unlink(marker)
    say("    ", name, ": ", r, " (", round(proc.time()[["elapsed"]] - t0), " s)")
}

## ---------------------------------------------------------------- packages
cat("run_all.R: starting with", R.version.string, "\n"); flush.console()
for (p in c("Rcpp", "microbenchmark", "extraDistr")) {
    cat("  loading package", p, "\n"); flush.console()
    if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
if (!requireNamespace("finitization", quietly = TRUE))
    stop("The finitization package is not installed. Install it first ",
         "(e.g. remotes::install_github('bogdanoancea/finitization') or R CMD INSTALL on the source tarball), then rerun.")
cat("  loading finitization, Rcpp and microbenchmark\n"); flush.console()
suppressPackageStartupMessages({library(Rcpp); library(microbenchmark)})
say("label = ", label, if (quick) "  (QUICK TEST RUN)")

## ---------------------------------------------------------------- machine info
sh <- function(cmd, args = character()) tryCatch(
    paste(suppressWarnings(system2(cmd, args, stdout = TRUE, stderr = TRUE)), collapse = "\n"),
    error = function(e) NA_character_)
rcmd <- function(...) sh(file.path(R.home("bin"), "R"), c("CMD", "config", ...))
step("machine info", {
    os <- Sys.info()[["sysname"]]
    info <- list(
        label = label, date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), quick = quick,
        sysname = os, release = Sys.info()[["release"]], version = Sys.info()[["version"]],
        machine = Sys.info()[["machine"]], R = R.version.string, R_platform = R.version$platform,
        logical_cores = parallel::detectCores(logical = TRUE),
        physical_cores = parallel::detectCores(logical = FALSE),
        CXX = rcmd("CXX"), CXX17 = rcmd("CXX17"), CXXFLAGS = rcmd("CXXFLAGS"), CXX17FLAGS = rcmd("CXX17FLAGS"),
        finitization = as.character(packageVersion("finitization")),
        finitization_built = paste(packageDescription("finitization")[["Built"]], collapse = " "),
        finitization_sha = paste(c(packageDescription("finitization")[["RemoteSha"]], ""), collapse = ""),
        Rcpp = as.character(packageVersion("Rcpp")),
        microbenchmark = as.character(packageVersion("microbenchmark")),
        extraDistr = as.character(packageVersion("extraDistr")))
    mv <- c(Sys.getenv("R_MAKEVARS_USER"), file.path(Sys.getenv("HOME"), ".R", if (os == "Windows") "Makevars.win" else "Makevars"),
            file.path(Sys.getenv("HOME"), ".R", "Makevars"))
    mv <- unique(mv[nzchar(mv) & file.exists(mv)])
    info$user_makevars <- if (length(mv)) paste(vapply(mv, function(f) paste(readLines(f), collapse = "\n"), ""), collapse = "\n") else "none"
    cxx <- strsplit(trimws(info$CXX), " +")[[1]][1]
    info$compiler_version <- sh(cxx, "--version")
    if (os == "Darwin") {
        info$cpu <- sh("sysctl", c("-n", "machdep.cpu.brand_string"))
        info$model <- sh("sysctl", c("-n", "hw.model"))
        hw <- strsplit(sh("system_profiler", "SPHardwareDataType"), "\n")[[1]]
        info$hardware <- grep("serial|uuid|udid", hw, ignore.case = TRUE, invert = TRUE, value = TRUE)
        info$sysctl_hw <- sh("sh", c("-c", shQuote("sysctl hw.memsize hw.l1icachesize hw.l1dcachesize hw.l2cachesize hw.l3cachesize hw.cachelinesize hw.perflevel0.physicalcpu hw.perflevel1.physicalcpu hw.perflevel0.l2cachesize hw.perflevel1.l2cachesize 2>/dev/null")))
        info$power <- sh("pmset", "-g")
        info$clang <- sh("clang", "--version")
    } else if (os == "Windows") {
        ps <- function(x) sh("powershell", c("-NoProfile", "-Command", shQuote(x)))
        info$os_caption <- ps("Get-CimInstance Win32_OperatingSystem | Format-List Caption,Version,OSArchitecture")
        info$cpu <- ps("Get-CimInstance Win32_Processor | Format-List Name,NumberOfCores,NumberOfLogicalProcessors,MaxClockSpeed,L2CacheSize,L3CacheSize")
        info$memory <- ps("(Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory")
        info$computer <- ps("Get-CimInstance Win32_ComputerSystem | Format-List Manufacturer,Model")
        info$power_plan <- sh("powercfg", "/getactivescheme")
    } else {
        info$cpu <- sh("lscpu")
        info$memory <- sh("sh", c("-c", shQuote("grep MemTotal /proc/meminfo")))
    }
    info$sessionInfo <- paste(capture.output(sessionInfo()), collapse = "\n")
    txt <- vapply(names(info), function(k) paste0("### ", k, "\n", paste(info[[k]], collapse = "\n"), "\n"), "")
    writeLines(txt, file.path(out_dir, "machine_info.txt"))
    short <- c("label", "date", "sysname", "release", "machine", "R", "R_platform", "logical_cores",
               "physical_cores", "CXX", "CXXFLAGS", "user_makevars", "finitization", "finitization_sha", "Rcpp", "cpu")
    wcsv(data.frame(key = short, value = vapply(short, function(k) gsub("\n", " | ", paste(info[[k]], collapse = " ")), "")),
         "machine_info.csv")
    say("    CPU: ", gsub("\n", " | ", info$cpu)); say("    compiler: ", info$CXX, "  ", info$CXXFLAGS)
}, key = "info", out = "machine_info.csv")

## ---------------------------------------------------------------- Windows: force the matching Rtools
# Other compilers on PATH (Cygwin, MSYS2) can be picked up by sourceCpp() and fail, or build code
# that crashes R. Put the Rtools meant for this R first on PATH (R 4.5 -> Rtools45, R 4.6 -> Rtools46).
if (.Platform$OS.type == "windows") {
    rtv  <- paste0(R.version$major, substr(R.version$minor, 1, 1))
    cand <- unlist(lapply(as.character(as.integer(rtv) - 0:3), function(v)
        c(Sys.getenv(paste0("RTOOLS", v, "_HOME")), paste0("C:/rtools", v))))
    cand <- cand[nzchar(cand) & dir.exists(cand)]
    if (!length(cand)) stop("No Rtools found (looked for Rtools", rtv, " and older in C:/). ",
                            "Install Rtools", rtv, " from https://cran.r-project.org/bin/windows/Rtools/")
    rt <- cand[1]
    if (!grepl(rtv, rt, fixed = TRUE))
        say("WARNING: Rtools", rtv, " (the one for this R) is not installed; using ", rt,
            ". Compiled code may crash R: install Rtools", rtv, " if the C++ steps fail.")
    Sys.setenv(PATH = paste(file.path(rt, "x86_64-w64-mingw32.static.posix", "bin"),
                            file.path(rt, "usr", "bin"), Sys.getenv("PATH"), sep = ";"))
    gxx <- normalizePath(Sys.which("g++"), winslash = "/", mustWork = FALSE)
    say("Rtools: ", rt, "; g++ = ", gxx, "; make = ", Sys.which("make"))
    if (grepl("cygwin|msys64", gxx, ignore.case = TRUE))
        stop("g++ still resolves to ", gxx, " (Cygwin/MSYS2), not Rtools. Remove it from PATH and rerun.")
}

## ---------------------------------------------------------------- compile the C++ benchmarks
step("compile C++ benchmarks (Rcpp)", {
    for (f in c("bench_unif_rand.cpp", "bench_poiss_vs_xor.cpp", "poisson_relative.cpp",
                "branch_penalty.cpp", "memory_access.cpp", "unroll_bench.cpp", "pair_unroll.cpp")) {
        say("    compiling ", f)
        sourceCpp(file.path(here, "cpp", f), rebuild = TRUE, env = globalenv())
    }
}, key = "compile")

## ---------------------------------------------------------------- speedups
# Same protocol as speedup_ci.R, plus CSV output of every replicate.
no      <- 1e6
batches <- 5L
target  <- 0.05
Rrep    <- if (quick) 5L else 50L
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
time_many <- function(fun, R = Rrep) vapply(seq_len(R), function(i) time_one(fun), 0)
mean_ci <- function(x, level = 0.95) {
    x <- x[is.finite(x)]; n <- length(x); m <- mean(x); se <- sd(x) / sqrt(n)
    tc <- qt(1 - (1 - level) / 2, df = n - 1)
    c(mean = m, lo = m - tc * se, hi = m + tc * se, n = n)
}
pars <- list(pois = list(n = 3L, theta = 0.10), nbin = list(n = 3L, q = 0.10, k = 5L),
             bin = list(n = 3L, p = 0.10, N = 10L), log = list(n = 3L, theta = 0.10))
parents <- list(
    Poisson     = function() stats::rpois(no, lambda = pars$pois$theta),
    NegBin      = function() stats::rnbinom(no, size = pars$nbin$k, prob = 1 - pars$nbin$q),
    Binomial    = function() stats::rbinom(no, size = pars$bin$N, prob = pars$bin$p),
    Logarithmic = function() extraDistr::rlgser(no, pars$log$theta) - 1L)
fins <- list(
    Poisson     = function() finitization::rpois(pars$pois$n, pars$pois$theta, no),
    NegBin      = function() finitization::rnegbinom(pars$nbin$n, pars$nbin$q, pars$nbin$k, no),
    Binomial    = function() finitization::rbinom(pars$bin$n, pars$bin$p, pars$bin$N, no),
    Logarithmic = function() finitization::rlog(pars$log$n, pars$log$theta, no))
pmfs <- list(
    Poisson     = function() finitization::dpois(pars$pois$n, pars$pois$theta)$prob,
    NegBin      = function() finitization::dnegbinom(pars$nbin$n, pars$nbin$q, pars$nbin$k)$prob,
    Binomial    = function() finitization::dbinom(pars$bin$n, pars$bin$p, pars$bin$N)$prob,
    Logarithmic = function() finitization::dlog(pars$log$n, pars$log$theta)$prob)
summarise <- function(raw, what) {
    do.call(rbind, lapply(names(parents), function(fam) {
        r <- raw[raw$family == fam, ]
        pc <- mean_ci(r$parent_s); fc <- mean_ci(r$fin_s); sc <- mean_ci(r$parent_s / r$fin_s)
        data.frame(machine = label, sampler = what, family = fam,
                   parent_mean_ms = 1e3 * pc[["mean"]], parent_lo_ms = 1e3 * pc[["lo"]], parent_hi_ms = 1e3 * pc[["hi"]],
                   fin_mean_ms = 1e3 * fc[["mean"]], fin_lo_ms = 1e3 * fc[["lo"]], fin_hi_ms = 1e3 * fc[["hi"]],
                   speedup = sc[["mean"]], speedup_lo = sc[["lo"]], speedup_hi = sc[["hi"]], R = sc[["n"]])
    }))
}
run_speedup <- function(finfuns, what) {
    raw <- do.call(rbind, lapply(names(parents), function(fam) {
        say("    ", what, ": ", fam)
        tf <- time_many(finfuns[[fam]]); tp <- time_many(parents[[fam]])
        data.frame(machine = label, sampler = what, family = fam, replicate = seq_len(Rrep), parent_s = tp, fin_s = tf)
    }))
    s <- summarise(raw, what)
    print(s[, c("family", "parent_mean_ms", "fin_mean_ms", "speedup", "speedup_lo", "speedup_hi")], row.names = FALSE, digits = 4)
    list(raw = raw, summary = s)
}
step("speedup, package generators", {
    sp <- run_speedup(fins, "package")
    wcsv(sp$summary, "speedup_package.csv"); wcsv(sp$raw, "speedup_package_replicates.csv")
}, key = "pkg", out = "speedup_package.csv")
# The earlier, branching form of the package's alias loop (B = 16; alias_un16 in
# cpp/unroll_bench.cpp), building the alias table on every call as the package does, on the same pmf.
step("speedup, branching alias loop", {
    alias_funs <- lapply(pmfs, function(pf) { force(pf); function() { tb <- alias_tables(pf()); alias_un16(no, tb$prob, tb$alias) } })
    sp <- run_speedup(alias_funs, "branching_alias")
    wcsv(sp$summary, "speedup_branching_alias.csv"); wcsv(sp$raw, "speedup_branching_alias_replicates.csv")
}, key = "branching", out = "speedup_branching_alias.csv")

# Same as the previous step, with the branchless alias step that the package uses (alias_pair16
# in cpp/unroll_bench.cpp).
step("speedup, copy of the branchless alias loop", {
    pair_funs <- lapply(pmfs, function(pf) { force(pf); function() { tb <- alias_tables(pf()); alias_pair16(no, tb$prob, tb$alias) } })
    sp <- run_speedup(pair_funs, "alias_pair")
    wcsv(sp$summary, "speedup_alias_pair.csv"); wcsv(sp$raw, "speedup_alias_pair_replicates.csv")
}, key = "pair", out = "speedup_alias_pair.csv")

## ---------------------------------------------------------------- microbenchmarks
iters <- if (quick) 2e7 else 2e8
runs  <- if (quick) 2L else 5L
step("unif_rand cost", {
    v <- vapply(seq_len(runs), function(i) bench_unif_rand_cpp(iters)[["ns_per_call"]], 0)
    d <- data.frame(machine = label, run = seq_len(runs), iters = iters, ns_per_call = v)
    wcsv(d, "unif_rand.csv"); say("    unif_rand ns/call, median of ", runs, ": ", signif(median(v), 4))
}, key = "unif", out = "unif_rand.csv")
step("std::poisson_distribution vs std::uniform_real_distribution (mt19937_64)", {
    d <- do.call(rbind, lapply(seq_len(runs), function(i) cbind(machine = label, run = i, poisson_relative(iters, 1.0))))
    wcsv(d, "std_poisson.csv")
    say("    median T_unif = ", signif(median(d$uniform_ns), 4), " ns, T_pois = ", signif(median(d$poisson_ns), 4),
        " ns, R_pois = ", signif(median(d$R_pois), 4))
}, key = "stdpois", out = "std_poisson.csv")
step("R::rpois vs xorshift32", {
    d <- do.call(rbind, lapply(seq_len(runs), function(i) {
        r <- bench_rpois_relative_xorshift(iters, 1.0, 5e6, 123456789L)
        data.frame(machine = label, run = i, iters = r$iters, lambda = r$lambda, xorshift_ns = r$ns_per_call_xorshift32,
                   rpois_ns = r$ns_per_call_rpois_scalar, R_pois_xorshift = r$R_pois_xorshift)
    }))
    wcsv(d, "rpois_xorshift.csv")
    say("    median T_xs = ", signif(median(d$xorshift_ns), 4), " ns, T_rpois = ", signif(median(d$rpois_ns), 4),
        " ns, ratio = ", signif(median(d$R_pois_xorshift), 4))
}, key = "xorshift", out = "rpois_xorshift.csv")
step("branch misprediction penalty", {
    d <- do.call(rbind, lapply(seq_len(runs), function(i) cbind(machine = label, run = i, branch_penalty())))
    d$sink <- NULL
    wcsv(d, "branch_penalty.csv")
    say("    plain if/else:  median easy = ", signif(median(d$easy_ns_per_iter), 4), " ns, hard = ",
        signif(median(d$hard_ns_per_iter), 4), " ns, ratio = ", signif(median(d$ratio), 4))
    say("    forced branch:  median easy = ", signif(median(d$easy_forced_branch_ns), 4), " ns, hard = ",
        signif(median(d$hard_forced_branch_ns), 4), " ns, ratio = ", signif(median(d$ratio_forced_branch), 4))
}, key = "branch", out = "branch_penalty.csv")
step("random vs sequential loads", {
    mruns <- if (quick) 1L else 3L
    d <- do.call(rbind, lapply(seq_len(mruns), function(i) { say("    run ", i, " of ", mruns); cbind(machine = label, run = i, memory_access(iters)) }))
    wcsv(d, "memory_access.csv")
    m <- aggregate(cbind(seq_ns, rand_ns, ratio) ~ K + size_MB, data = d, FUN = median)
    print(m, row.names = FALSE, digits = 4)
}, key = "memory", out = "memory_access.csv")

## ---------------------------------------------------------------- block (unroll) factor
step("block (unroll) factor B of the alias sampler", {
    times <- if (quick) 5L else 25L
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
            un1 = alias_un1(1e6L, tb$prob, tb$alias), un2 = alias_un2(1e6L, tb$prob, tb$alias),
            un4 = alias_un4(1e6L, tb$prob, tb$alias), un8 = alias_un8(1e6L, tb$prob, tb$alias),
            un16 = alias_un16(1e6L, tb$prob, tb$alias), un32 = alias_un32(1e6L, tb$prob, tb$alias),
            unif = unif_only(1e6L), times = times, control = list(order = "random"))
        s <- summary(mb, unit = "ms")
        res[[length(res) + 1]] <- data.frame(machine = label, K = n + 1L, expr = s$expr, median_ms = s$median, min_ms = s$min)
    }
    out <- do.call(rbind, res)
    wcsv(out, "block_factor_branching.csv")
    w <- reshape(out[, c("K", "expr", "median_ms")], idvar = "K", timevar = "expr", direction = "wide")
    names(w) <- sub("median_ms.", "", names(w)); print(w, row.names = FALSE, digits = 4)
}, key = "block", out = "block_factor_branching.csv")

## ---------------------------------------------------------------- block factor, branchless alias step
step("block factor B of the branchless alias sampler", {
    times <- if (quick) 5L else 25L
    res <- list()
    for (n in c(3L, 8L, 10L, 16L, 32L)) {
        pmf <- finitization::dpois(n, 0.5)$prob
        tb <- alias_tables(pmf)
        set.seed(7); ref <- alias_un1(1000L, tb$prob, tb$alias)
        for (u in c(1, 2, 4, 8, 16, 32)) {
            set.seed(7)
            stopifnot(identical(ref, get(paste0("pair_un", u))(1000L, tb$prob, tb$alias)))
        }
        mb <- microbenchmark(
            un1 = pair_un1(1e6L, tb$prob, tb$alias), un2 = pair_un2(1e6L, tb$prob, tb$alias),
            un4 = pair_un4(1e6L, tb$prob, tb$alias), un8 = pair_un8(1e6L, tb$prob, tb$alias),
            un16 = pair_un16(1e6L, tb$prob, tb$alias), un32 = pair_un32(1e6L, tb$prob, tb$alias),
            unif = unif_only(1e6L), times = times, control = list(order = "random"))
        s <- summary(mb, unit = "ms")
        res[[length(res) + 1]] <- data.frame(machine = label, K = n + 1L, expr = s$expr, median_ms = s$median, min_ms = s$min)
    }
    out <- do.call(rbind, res)
    wcsv(out, "block_factor_branchless.csv")
    w <- reshape(out[, c("K", "expr", "median_ms")], idvar = "K", timevar = "expr", direction = "wide")
    names(w) <- sub("median_ms.", "", names(w)); print(w, row.names = FALSE, digits = 4)
}, key = "block_pair", out = "block_factor_branchless.csv")

## ---------------------------------------------------------------- block factor of the installed package
# The previous step times a copy of the loop, which is split into three loops per block; the package uses two, and
# compilers treat them differently. This step times the installed package itself through its own option.
step("block factor B of the installed package", {
    if (!"tuneBlockFactor" %in% getNamespaceExports("finitization"))
        stop("the installed finitization package is too old (no tuneBlockFactor()): reinstall it from GitHub master, restart R and rerun")
    draw <- getFromNamespace("rvalues_pmf", "finitization")
    old_opt <- options(finitization.block = NULL)
    times <- if (quick) 5L else 25L
    res <- list()
    for (n in c(3L, 8L, 10L, 16L, 32L)) {
        pmf <- finitization::dpois(n, 0.5)$prob
        set.seed(7); ref <- draw(pmf, 1003L)
        for (u in c(1, 2, 4, 8, 16, 32)) {
            options(finitization.block = u); set.seed(7)
            stopifnot(identical(ref, draw(pmf, 1003L)))
        }
        f <- function(u) { options(finitization.block = u); draw(pmf, 1e6L) }
        mb <- microbenchmark(un1 = f(1), un2 = f(2), un4 = f(4), un8 = f(8), un16 = f(16), un32 = f(32),
                             unif = unif_only(1e6L), times = times, control = list(order = "random"))
        s <- summary(mb, unit = "ms")
        res[[length(res) + 1]] <- data.frame(machine = label, K = n + 1L, expr = s$expr, median_ms = s$median, min_ms = s$min)
    }
    options(old_opt)
    out <- do.call(rbind, res)
    wcsv(out, "block_factor_package.csv")
    w <- reshape(out[, c("K", "expr", "median_ms")], idvar = "K", timevar = "expr", direction = "wide")
    names(w) <- sub("median_ms.", "", names(w)); print(w, row.names = FALSE, digits = 4)
}, key = "block_pkg", out = "block_factor_package.csv")

## ---------------------------------------------------------------- pack the results
say("done; results are in ", out_dir)
zipped <- tryCatch({
    old <- setwd(here); on.exit(setwd(old))
    utils::zip(paste0("results_", label, ".zip"), basename(out_dir), flags = "-r9Xq") == 0
}, error = function(e) FALSE, warning = function(w) FALSE)
if (isTRUE(zipped)) say("zipped as results_", label, ".zip") else say("no zip tool found; the results are only in the folder")
