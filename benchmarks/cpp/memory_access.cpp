// Sequential and random indexed loads from arrays of increasing size.
#include <Rcpp.h>
#include <chrono>
#include <cstdint>
#include <vector>

static inline uint64_t lcg_next(uint64_t &s) { s = s * 6364136223846793005ULL + 1ULL; return s; }

static double ns_per_iter(std::size_t iters, const std::vector<double>& arr, bool random_access) {
    volatile double sink = 0.0;
    uint64_t state = 0xDEADBEEFCAFEBABEULL;
    const std::size_t K = arr.size();
    auto t0 = std::chrono::high_resolution_clock::now();
    if (!random_access) {
        for (std::size_t i = 0; i < iters; ++i) sink += arr[i & (K - 1)];
    } else {
        for (std::size_t i = 0; i < iters; ++i) { std::size_t j = (std::size_t)(lcg_next(state) & (K - 1)); sink += arr[j]; }
    }
    auto t1 = std::chrono::high_resolution_clock::now();
    std::chrono::duration<double> dt = t1 - t0;
    return (dt.count() * 1e9) / (double)iters;
}

// [[Rcpp::export]]
Rcpp::DataFrame memory_access(double iters_d = 2e8) {
    const std::size_t iters = (std::size_t)iters_d;
    std::vector<double> Kv, mb, seq, rnd, ratio;
    for (int p = 10; p <= 24; ++p) {
        std::size_t K = (std::size_t)1 << p;
        std::vector<double> arr(K);
        for (std::size_t i = 0; i < K; ++i) arr[i] = 1.0 + (double)(i & 7);
        ns_per_iter(1000000, arr, false);
        ns_per_iter(1000000, arr, true);
        double s = ns_per_iter(iters, arr, false);
        double r = ns_per_iter(iters, arr, true);
        Kv.push_back((double)K); mb.push_back((K * sizeof(double)) / 1e6);
        seq.push_back(s); rnd.push_back(r); ratio.push_back(r / s);
        Rcpp::checkUserInterrupt();
    }
    return Rcpp::DataFrame::create(Rcpp::_["K"] = Kv, Rcpp::_["size_MB"] = mb, Rcpp::_["seq_ns"] = seq,
                                   Rcpp::_["rand_ns"] = rnd, Rcpp::_["ratio"] = ratio);
}
