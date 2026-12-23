// std::poisson_distribution relative to std::uniform_real_distribution (mt19937_64).
#include <Rcpp.h>
#include <chrono>
#include <cstdint>
#include <random>

static volatile double sink_d = 0.0;
static volatile uint64_t sink_u = 0;

static double ns_per_call_uniform(std::size_t iters) {
    std::mt19937_64 rng(0xDEADBEEFCAFEBABEULL);
    std::uniform_real_distribution<double> unif(0.0, 1.0);
    for (int i = 0; i < 1000000; ++i) sink_d += unif(rng);
    auto t0 = std::chrono::high_resolution_clock::now();
    for (std::size_t i = 0; i < iters; ++i) sink_d += unif(rng);
    auto t1 = std::chrono::high_resolution_clock::now();
    std::chrono::duration<double> dt = t1 - t0;
    return (dt.count() * 1e9) / (double)iters;
}

static double ns_per_call_poisson(std::size_t iters, double lambda) {
    std::mt19937_64 rng(0x123456789ABCDEF0ULL);
    std::poisson_distribution<int> pois(lambda);
    for (int i = 0; i < 200000; ++i) sink_u += (uint64_t)pois(rng);
    auto t0 = std::chrono::high_resolution_clock::now();
    for (std::size_t i = 0; i < iters; ++i) sink_u += (uint64_t)pois(rng);
    auto t1 = std::chrono::high_resolution_clock::now();
    std::chrono::duration<double> dt = t1 - t0;
    return (dt.count() * 1e9) / (double)iters;
}

// [[Rcpp::export]]
Rcpp::DataFrame poisson_relative(double iters_d = 2e8, double lambda = 1.0) {
    const std::size_t iters = (std::size_t)iters_d;
    double u = ns_per_call_uniform(iters);
    double p = ns_per_call_poisson(iters, lambda);
    return Rcpp::DataFrame::create(Rcpp::_["iters"] = iters_d, Rcpp::_["lambda"] = lambda,
                                   Rcpp::_["uniform_ns"] = u, Rcpp::_["poisson_ns"] = p,
                                   Rcpp::_["R_pois"] = p / u);
}
