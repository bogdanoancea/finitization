#include <Rcpp.h>
#include <cstdint>
#include <vector>
using namespace Rcpp;

// Branchless alias sampler (as in the package since commit 3e76f1b) with block factor UN.
// The result is read from pair[2j + (f < cutoff[j])], pair[2j] = alias[j], pair[2j+1] = j.
template <int UN>
IntegerVector pair_unroll(int no, NumericVector cutoff_, IntegerVector alias_) {
    const int K = cutoff_.size();
    const double* __restrict__ cutoff = cutoff_.begin();
    std::vector<int> pairv(2 * K);
    for (int i = 0; i < K; ++i) { pairv[2 * i] = alias_[i]; pairv[2 * i + 1] = i; }
    const int* __restrict__ pair = pairv.data();
    IntegerVector out(no);
    int* __restrict__ p = out.begin();
    GetRNGstate();
    const double Kd = (double)K;
    const int nU = (no / UN) * UN;
    for (int t = 0; t < nU; t += UN, p += UN) {
        double uK[UN]; uint32_t j[UN]; float f[UN];
        for (int i = 0; i < UN; ++i) uK[i] = unif_rand() * Kd;
        for (int i = 0; i < UN; ++i) { const double uki = uK[i]; const uint32_t ji = (uint32_t)uki; j[i] = ji; f[i] = (float)(uki - (double)ji); }
        for (int i = 0; i < UN; ++i) { const uint32_t jj = j[i]; p[i] = pair[2 * jj + ((double)f[i] < cutoff[jj])]; }
    }
    for (int r = nU; r < no; ++r, ++p) {
        const double uK = unif_rand() * Kd; const uint32_t j = (uint32_t)uK; const double f = uK - (double)j;
        *p = pair[2 * j + (f < cutoff[j])];
    }
    PutRNGstate();
    return out;
}
// [[Rcpp::export]]
IntegerVector pair_un1(int no, NumericVector c, IntegerVector a) { return pair_unroll<1>(no, c, a); }
// [[Rcpp::export]]
IntegerVector pair_un2(int no, NumericVector c, IntegerVector a) { return pair_unroll<2>(no, c, a); }
// [[Rcpp::export]]
IntegerVector pair_un4(int no, NumericVector c, IntegerVector a) { return pair_unroll<4>(no, c, a); }
// [[Rcpp::export]]
IntegerVector pair_un8(int no, NumericVector c, IntegerVector a) { return pair_unroll<8>(no, c, a); }
// [[Rcpp::export]]
IntegerVector pair_un16(int no, NumericVector c, IntegerVector a) { return pair_unroll<16>(no, c, a); }
// [[Rcpp::export]]
IntegerVector pair_un32(int no, NumericVector c, IntegerVector a) { return pair_unroll<32>(no, c, a); }
