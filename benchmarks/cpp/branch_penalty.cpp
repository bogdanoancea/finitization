// Cost of a predictable and of an unpredictable conditional branch. Compiled through Rcpp, so
// that R's own compiler and flags are used.
#include <Rcpp.h>
#include <cstdint>
#include <vector>
#include <random>
#include <chrono>

static inline uint64_t now_ns() {
    using clock = std::chrono::steady_clock;
    return (uint64_t)std::chrono::duration_cast<std::chrono::nanoseconds>(
            clock::now().time_since_epoch()).count();
}

// [[Rcpp::export]]
Rcpp::DataFrame branch_penalty() {
    const std::size_t N = 50ULL * 1000ULL * 1000ULL; // 50M iterations
    std::vector<std::uint8_t> pattern_easy(N);
    std::vector<std::uint8_t> pattern_hard(N);
    for (std::size_t i = 0; i < N / 2; ++i) pattern_easy[i] = 0;
    for (std::size_t i = N / 2; i < N; ++i) pattern_easy[i] = 1;
    std::mt19937_64 rng(123456789ULL);
    std::bernoulli_distribution bern(0.5);
    for (std::size_t i = 0; i < N; ++i) pattern_hard[i] = bern(rng) ? 1 : 0;
    volatile std::uint64_t sink = 0;
    const std::size_t W = (N < 1000000ULL) ? N : 1000000ULL;
    for (std::size_t i = 0; i < W; ++i) { if (pattern_easy[i] == 0) sink += 1; else sink += 2; }
    uint64_t t0 = now_ns();
    for (std::size_t i = 0; i < N; ++i) { if (pattern_easy[i] == 0) { sink += 1; } else { sink += 2; } }
    uint64_t t1 = now_ns();
    double easy = (double)(t1 - t0) / (double)N;
    t0 = now_ns();
    for (std::size_t i = 0; i < N; ++i) { if (pattern_hard[i] == 0) { sink += 1; } else { sink += 2; } }
    t1 = now_ns();
    double hard = (double)(t1 - t0) / (double)N;
    // Same two loops with an empty asm statement in one arm. Current compilers often turn the
    // plain if/else above into a branch-free select (then easy == hard); the asm statement
    // cannot be executed speculatively, so here the compiler must emit a real conditional branch.
    t0 = now_ns();
    for (std::size_t i = 0; i < N; ++i) { if (pattern_easy[i] == 0) { __asm__ __volatile__("" ::: "memory"); sink += 1; } else { sink += 2; } }
    t1 = now_ns();
    double easy_f = (double)(t1 - t0) / (double)N;
    t0 = now_ns();
    for (std::size_t i = 0; i < N; ++i) { if (pattern_hard[i] == 0) { __asm__ __volatile__("" ::: "memory"); sink += 1; } else { sink += 2; } }
    t1 = now_ns();
    double hard_f = (double)(t1 - t0) / (double)N;
    return Rcpp::DataFrame::create(Rcpp::_["easy_ns_per_iter"] = easy, Rcpp::_["hard_ns_per_iter"] = hard,
                                   Rcpp::_["ratio"] = hard / easy,
                                   Rcpp::_["easy_forced_branch_ns"] = easy_f, Rcpp::_["hard_forced_branch_ns"] = hard_f,
                                   Rcpp::_["ratio_forced_branch"] = hard_f / easy_f, Rcpp::_["sink"] = (double)sink);
}
