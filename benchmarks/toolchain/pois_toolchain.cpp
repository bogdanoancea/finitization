// Normalized Poisson RNG cost under different compilers on the same machine
// (Reviewer 1, comment 4: separating compiler/standard library from OS).
//
// Measures, for lambda = 1, the mean nanoseconds per call of
//   - std::uniform_real_distribution<double>  (T_unif)
//   - std::poisson_distribution<int>          (T_pois_std)
//   - xorshift32                              (T_xs)
//   - a fixed, self-contained Poisson sampler (inversion; same source for every
//     compiler, uses std::exp from the platform libm)  (T_pois_inv)
// and reports R_pois = T_pois_std / T_unif and R_inv_xs = T_pois_inv / T_xs.
//
// Build and run, e.g.:
//   clang++ -O3 -std=c++17 pois_toolchain.cpp -o pois_clang && ./pois_clang
//   g++-16  -O3 -std=c++17 pois_toolchain.cpp -o pois_gcc   && ./pois_gcc
// and, for Linux on the same machine (Docker, arm64):
//   docker run --rm -v $PWD:/w -w /w gcc:14 sh -c 'g++ -O3 -std=c++17 pois_toolchain.cpp -o /tmp/p && /tmp/p'
// Results on an Apple M1 Max: results_m1max.csv
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <random>
#include <algorithm>
#include <vector>

static volatile double sink_d;
static volatile long long sink_i;

struct XS { uint32_t s = 2463534242u; inline uint32_t next() { s ^= s << 13; s ^= s >> 17; s ^= s << 5; return s; } };

// Poisson by sequential inversion, driven by xorshift32 uniforms.
static inline int pois_inv(XS& g, double lambda, double emL) {
    double u = (g.next() + 0.5) * (1.0 / 4294967296.0);
    int k = 0; double p = emL, F = p;
    while (u > F && k < 100) { ++k; p *= lambda / k; F += p; }
    return k;
}

template <class F>
static double time_ns(long long N, F&& f) {
    auto t0 = std::chrono::steady_clock::now();
    f(N);
    auto t1 = std::chrono::steady_clock::now();
    return std::chrono::duration<double, std::nano>(t1 - t0).count() / N;
}

int main(int argc, char** argv) {
    const long long N = (argc > 1) ? atoll(argv[1]) : 200000000LL;
    const int reps = (argc > 2) ? atoi(argv[2]) : 5;
    const double lambda = 1.0, emL = std::exp(-lambda);
    std::vector<double> tu, tp, tx, ti;
    for (int r = 0; r < reps; ++r) {
        std::mt19937 eng(12345u + r);
        std::uniform_real_distribution<double> U(0.0, 1.0);
        std::poisson_distribution<int> P(lambda);
        tu.push_back(time_ns(N, [&](long long n) { double s = 0; for (long long i = 0; i < n; ++i) s += U(eng); sink_d = s; }));
        tp.push_back(time_ns(N, [&](long long n) { long long s = 0; for (long long i = 0; i < n; ++i) s += P(eng); sink_i = s; }));
        XS g;
        tx.push_back(time_ns(N, [&](long long n) { long long s = 0; for (long long i = 0; i < n; ++i) s += g.next(); sink_i = s; }));
        ti.push_back(time_ns(N, [&](long long n) { long long s = 0; for (long long i = 0; i < n; ++i) s += pois_inv(g, lambda, emL); sink_i = s; }));
    }
    auto med = [](std::vector<double> v) { std::sort(v.begin(), v.end()); return v[v.size() / 2]; };
    double u = med(tu), p = med(tp), x = med(tx), i = med(ti);
#if defined(__clang__)
    const char* cc = "clang";
#elif defined(__GNUC__)
    const char* cc = "gcc";
#else
    const char* cc = "other";
#endif
    std::printf("compiler,version,T_unif_ns,T_pois_std_ns,R_pois,T_xs_ns,T_pois_inv_ns,R_inv_xs\n");
    std::printf("%s,%s,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f\n", cc, __VERSION__, u, p, p / u, x, i, i / x);
    return 0;
}
