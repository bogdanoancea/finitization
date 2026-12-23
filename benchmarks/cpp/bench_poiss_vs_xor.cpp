// Purpose: benchmark Poisson random number generation against a lightweight
// XOR-based uniform RNG under identical computational workloads.
// The goal is to quantify the relative computational overhead of the
// Poisson sampler, isolating algorithmic cost from baseline RNG cost.
#include <Rcpp.h>
#include <Rmath.h>
#include <chrono>
#include <cstdint>

using namespace Rcpp;

// Simple integer RNG baseline (xorshift32)
static inline uint32_t xorshift32(uint32_t &s) {
    s ^= s << 13;
    s ^= s >> 17;
    s ^= s << 5;
    return s;
}

static volatile double   sink_p = 0.0;
static volatile uint64_t sink_i = 0;

// [[Rcpp::export]]
List bench_rpois_relative_xorshift(double iters = 2e8,
                                   double lambda = 1.0,
                                   double warmup = 5e6,
                                   int seed = 123456789) {
    const std::size_t N = static_cast<std::size_t>(iters);
    const std::size_t W = static_cast<std::size_t>(warmup);
    uint32_t seed32 = static_cast<uint32_t>(seed);

    // -------------------- Warm-up --------------------
    {
        uint32_t s = seed32;
        for (std::size_t i = 0; i < W; ++i)
            sink_i += xorshift32(s);
    }

    GetRNGstate();
    for (std::size_t i = 0; i < W; ++i)
        sink_p += R::rpois(lambda);
    PutRNGstate();

    // -------------------- Baseline: xorshift --------------------
    double ns_xs = 0.0;
    {
        uint32_t s = seed32;
        auto t0 = std::chrono::high_resolution_clock::now();
        for (std::size_t i = 0; i < N; ++i)
            sink_i += xorshift32(s);
        auto t1 = std::chrono::high_resolution_clock::now();
        ns_xs = (std::chrono::duration<double>(t1 - t0).count() * 1e9) / (double)N;
    }

    // -------------------- Poisson: R::rpois --------------------
    double ns_pois = 0.0;
    {
        GetRNGstate();
        auto t0 = std::chrono::high_resolution_clock::now();
        for (std::size_t i = 0; i < N; ++i)
            sink_p += R::rpois(lambda);
        auto t1 = std::chrono::high_resolution_clock::now();
        PutRNGstate();
        ns_pois = (std::chrono::duration<double>(t1 - t0).count() * 1e9) / (double)N;
    }

    return List::create(
        _["iters"] = (double)N,
        _["lambda"] = lambda,
        _["ns_per_call_xorshift32"] = ns_xs,
        _["ns_per_call_rpois_scalar"] = ns_pois,
        _["R_pois_xorshift"] = ns_pois / ns_xs,
        _["sinks"] = NumericVector::create((double)sink_i, sink_p)
    );
}
