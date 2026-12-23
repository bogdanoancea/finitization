// Microbenchmark evaluating the platform-dependent cost of R's core uniform RNG
// (unif_rand) by timing repeated calls within an initialized R session and
// reporting nanoseconds per call.

#include <Rcpp.h>
#include <Rmath.h>
#include <chrono>

using namespace Rcpp;

// [[Rcpp::export]]
NumericVector bench_unif_rand_cpp(double iters = 2e8) {
    const std::size_t N = static_cast<std::size_t>(iters);
    volatile double sink = 0.0;

    GetRNGstate();

    auto t0 = std::chrono::high_resolution_clock::now();
    for (std::size_t i = 0; i < N; ++i) {
        sink += unif_rand();
    }
    auto t1 = std::chrono::high_resolution_clock::now();

    PutRNGstate();

    std::chrono::duration<double> dt = t1 - t0;
    double ns_per_call = (dt.count() * 1e9) / static_cast<double>(N);

    // return ns/call and sink (to prevent optimization)
    return NumericVector::create(
        _["ns_per_call"] = ns_per_call,
        _["sink"]        = (double)sink
    );
}
