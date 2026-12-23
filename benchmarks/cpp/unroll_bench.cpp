#include <Rcpp.h>
#include <cstdint>
using namespace Rcpp;

// Alias tables (Vose) built from a pmf, as in the package.
// [[Rcpp::export]]
List alias_tables(NumericVector pmf) {
    const int K = pmf.size();
    NumericVector prob(K); IntegerVector alias(K);
    std::vector<double> P(K); std::vector<int> S, L;
    for (int i = 0; i < K; ++i) { P[i] = pmf[i] * K; (P[i] < 1.0 ? S : L).push_back(i); }
    while (!S.empty() && !L.empty()) {
        int s = S.back(); S.pop_back(); int g = L.back(); L.pop_back();
        prob[s] = P[s]; alias[s] = g; P[g] = (P[g] + P[s]) - 1.0;
        (P[g] < 1.0 ? S : L).push_back(g);
    }
    for (int i : L) { prob[i] = 1.0; alias[i] = i; }
    for (int i : S) { prob[i] = 1.0; alias[i] = i; }
    return List::create(_["prob"] = prob, _["alias"] = alias);
}

// [[Rcpp::export]]
IntegerVector alias_un1(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    const int* __restrict__ alias = alias_.begin();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 1;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 1
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 1
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 1
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = ((double)f[i] < cutoff[jj]) ? (int)jj : alias[jj]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = (f < cutoff[j]) ? (int)j : alias[j];
    }
    PutRNGstate();
    return out;
}

// [[Rcpp::export]]
IntegerVector alias_un2(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    const int* __restrict__ alias = alias_.begin();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 2;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 2
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 2
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 2
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = ((double)f[i] < cutoff[jj]) ? (int)jj : alias[jj]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = (f < cutoff[j]) ? (int)j : alias[j];
    }
    PutRNGstate();
    return out;
}

// [[Rcpp::export]]
IntegerVector alias_un4(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    const int* __restrict__ alias = alias_.begin();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 4;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 4
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 4
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 4
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = ((double)f[i] < cutoff[jj]) ? (int)jj : alias[jj]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = (f < cutoff[j]) ? (int)j : alias[j];
    }
    PutRNGstate();
    return out;
}

// [[Rcpp::export]]
IntegerVector alias_un8(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    const int* __restrict__ alias = alias_.begin();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 8;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 8
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 8
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 8
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = ((double)f[i] < cutoff[jj]) ? (int)jj : alias[jj]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = (f < cutoff[j]) ? (int)j : alias[j];
    }
    PutRNGstate();
    return out;
}

// [[Rcpp::export]]
IntegerVector alias_un16(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    const int* __restrict__ alias = alias_.begin();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 16;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 16
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 16
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 16
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = ((double)f[i] < cutoff[jj]) ? (int)jj : alias[jj]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = (f < cutoff[j]) ? (int)j : alias[j];
    }
    PutRNGstate();
    return out;
}

// [[Rcpp::export]]
IntegerVector alias_un32(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    const int* __restrict__ alias = alias_.begin();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 32;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 32
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 32
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 32
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = ((double)f[i] < cutoff[jj]) ? (int)jj : alias[jj]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = (f < cutoff[j]) ? (int)j : alias[j];
    }
    PutRNGstate();
    return out;
}

// [[Rcpp::export]]
double unif_only(int no) {
    GetRNGstate(); double s = 0; for (int i = 0; i < no; ++i) s += unif_rand(); PutRNGstate(); return s;
}

// Branchless variant of alias_un16, as in package version 0.2.0 after commit 3e76f1b:
// the result is read from a pair table indexed by the comparison,
// pair[2j] = alias[j], pair[2j+1] = j, so x = pair[2j + (f < cutoff[j])]. Same draws as alias_un16.
// [[Rcpp::export]]
IntegerVector alias_pair16(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    std::vector<int> pairv(2 * K);
    for (int i = 0; i < K; ++i) { pairv[2 * i] = alias_[i]; pairv[2 * i + 1] = i; }
    const int* __restrict__ pair = pairv.data();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    constexpr int UN = 16;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
#pragma GCC unroll 16
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
#pragma GCC unroll 16
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
#pragma GCC unroll 16
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = pair[2 * jj + ((double)f[i] < cutoff[jj])]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = pair[2 * j + (f < cutoff[j])];
    }
    PutRNGstate();
    return out;
}
