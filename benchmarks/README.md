# Benchmarks

Scripts and results of the performance measurements of the package, version 0.2.0. The scripts
need the installed package; none of this is part of the built R package.

| Script | What it measures | Time |
|---|---|---|
| `run_all.R` (with `cpp/`) | everything below marked *run_all*, on one machine | 20 to 30 min |
| `speedup_ci.R` | speed of the finitized generators relative to their parents; no compiler needed | 5 to 15 min |
| `sampleint_ci.R` | parent generator, `sample.int()` on the finitized pmf, and the package's generator | 5 to 15 min |
| `block_factor.R` | block factor of the branching alias loop, to compare C++ compilers | a few min |
| `mfps_check_timing.R` | cost of the runtime MFPS check; results in `mfps_check_timing.csv` | a few min |
| `toolchain/pois_toolchain.cpp` | cost of Poisson generation under different compilers on one machine | a few min |
| `mfps_root/` | numerical check that the equation defining the MFPS bound has one root (R, then Python with mpmath) | a few min |

Run each script from this folder, except `mfps_check_timing.R` (from the package root) and
`mfps_root/` (from its own folder). `run_all.R`, `speedup_ci.R` and `sampleint_ci.R` accept `quick`
for a short test run:

    Rscript run_all.R mymachine quick
    Rscript run_all.R mymachine
    Rscript speedup_ci.R
    Rscript sampleint_ci.R

Close other programs, plug in the charger and turn off power saving before a full run. On Windows,
install the Rtools version that matches your R. Timings depend on the processor, compiler and
system load, so a rerun will not give exactly the same numbers.

## Results

`results/` has one folder per machine. `results/runs.csv` gives the date and the R version of the run
behind each file; the files of one machine can come from different runs of the same script.

| File | Content | Script |
|---|---|---|
| `speedup_package.csv` | parent and finitized times (ms per 10^6 draws, n = 3), speedups with 95% CI over 50 replicates | run_all |
| `speedup_ci.csv` | the same, for the Apple M1 Max | `speedup_ci.R` |
| `speedup_branching_alias.csv` | the same, for a copy of the earlier, branching form of the alias loop | run_all |
| `*_replicates.csv` | the individual replicates (seconds per call) | run_all |
| `sampleint_ci.csv` | times and ratios for parent, `sample.int()` and finitized | `sampleint_ci.R` |
| `block_factor_package.csv` | block factors 1 to 32 of the installed package (median ms per 10^6 draws) | run_all |
| `block_factor_branching*.csv` | the same, for the branching loop | run_all, `block_factor.R` |
| `branch_penalty.csv` | predictable and unpredictable branch, ns per iteration | run_all |
| `memory_access.csv` | sequential and random loads, ns per load | run_all |
| `unif_rand.csv` | `unif_rand()`, ns per call | run_all |
| `std_poisson.csv` | `std::poisson_distribution` relative to `std::uniform_real_distribution` | run_all |
| `rpois_xorshift.csv` | `R::rpois` relative to xorshift32 | run_all |
| `machine_info.csv` | processor, compiler, flags and package versions | run_all |

`branch_penalty.csv` has two versions of each loop, because current compilers can turn the plain
if/else into branch-free code. The `forced_branch` columns use an empty `asm` statement that forces a
real conditional branch.

## Root of the MFPS equation

`mfps_root/mfps_root_uniqueness_output.txt` lists the sign changes found strictly inside the parameter
space. There is exactly one in every case except the binomial with n = N = 10, where the root is the
endpoint p = 1, so the whole parameter space is feasible.
