/*
 * Finitization.cpp
 *
 *  Created on: Jul 28, 2022
 *      Author: Bogdan Oancea
 */

#include "Finitization.h"
#include <cmath>
#include <limits>
using namespace std;

#ifndef RESTRICT
#if defined(__GNUC__) || defined(__clang__)
#define RESTRICT __restrict__
#else
#define RESTRICT
#endif
#endif

static const int K_LADDER_MAX = 8;

#if defined(_MSC_VER)
#define FORCEINLINE __forceinline
#else
#define FORCEINLINE __attribute__((always_inline)) inline
#endif

template<int K>
FORCEINLINE int sample_cdf_ladder(double u, const double* cdf, const int* idx) {
    int ix = 0;
    if  (K > 1) ix += (u > cdf[0]);
    if  (K > 2) ix += (u > cdf[1]);
    if  (K > 3) ix += (u > cdf[2]);
    if  (K > 4) ix += (u > cdf[3]);
    if  (K > 5) ix += (u > cdf[4]);
    if  (K > 6) ix += (u > cdf[5]);
    if  (K > 7) ix += (u > cdf[6]);
    // For K<=8, ix is in [0..K-1]
    return idx[ix];
}

FORCEINLINE int sample_cdf_ladder_runtime(int K, double u, const double* cdf, const int* idx) {
    switch (K) {
    case 1: return idx[0];
    case 2: return sample_cdf_ladder<2>(u, cdf, idx);
    case 3: return sample_cdf_ladder<3>(u, cdf, idx);
    case 4: return sample_cdf_ladder<4>(u, cdf, idx);
    case 5: return sample_cdf_ladder<5>(u, cdf, idx);
    case 6: return sample_cdf_ladder<6>(u, cdf, idx);
    case 7: return sample_cdf_ladder<7>(u, cdf, idx);
    case 8: return sample_cdf_ladder<8>(u, cdf, idx);
    default: {
        // fallback: loop / binary search / alias for larger K
        int ix = K - 1;
        for (int t = 0; t < K - 1; ++t) { if (u <= cdf[t]) { ix = t; break; } }
        return idx[ix];
    }
    }
}


Finitization::Finitization(int n): m_finitizationOrder(n), m_dprobs{nullptr}, m_finish{false}, m_probsSet{false} {
    // Memory allocation for alias method
    const int K = m_finitizationOrder + 1;
    m_alias = new int[K];
    m_aliasPair = new int[2 * K];
    m_prob = new double[K];
    m_values = new int[K];
    m_ntsfFirstTime = true;
    for(int i = 0; i <= n; i++)
        m_values[i] = i;

    // optional small-K PMF cache (allocated lazily in setProbs)
    m_pmf_small = nullptr;
    m_smallK    = false;
}

Finitization::~Finitization() {
    delete[] m_alias;
    delete[] m_aliasPair;
    delete[] m_prob;
    delete[] m_values;
    delete[] m_dprobs;
    if (m_pmf_small) {
        delete[] m_pmf_small;
        m_pmf_small = nullptr;
    }
}

void Finitization::setProbs(double* p_in, bool allowNegative) {
    const int K = m_finitizationOrder + 1;
    if (K <= 0) stop("Internal: K <= 0 in setProbs.");

    // 0) Negative probabilities mean the parameter is outside the MFPS.
    //    Either refuse to sample or (on explicit request) clamp them to 0.
    std::vector<double> pv(p_in, p_in + K);
    int nNeg = 0;
    for (int i = 0; i < K; ++i) {
        if (pv[i] < 0.0) {
            if (!allowNegative)
                stop("Cannot sample: the finitized probability P(X = %d) = %g is negative. "
                     "The parameter is outside the maximum feasible parameter space (MFPS).", i, pv[i]);
            pv[i] = 0.0;
            ++nNeg;
        }
    }
    if (nNeg > 0)
        Rcpp::warning("%d negative finitized probabilities were set to 0 before sampling: the parameter "
                      "is outside the MFPS and the draws do not follow the finitized distribution.", nNeg);
    const double* p = pv.data();

    // 1) Normalize p -> prob
    double sum = 0.0;
    for (int i = 0; i < K; ++i) {
        if (p[i] < 0.0)
            stop("Cannot sample: the finitized probability P(X = %d) = %g is negative. "
                 "The parameter is outside the maximum feasible parameter space (MFPS).", i, p[i]);
        sum += p[i];
    }
    if (sum <= 0.0) stop("Sum of probabilities is zero in setProbs().");
    const double inv_sum = 1.0 / sum;

    // --- small-K PMF cache for macOS CDF ladder (K <= K_LADDER_MAX) ---
    if (K <= K_LADDER_MAX) {
        if (!m_pmf_small) {
            m_pmf_small = new double[K];
        }
        for (int i = 0; i < K; ++i) {
            m_pmf_small[i] = p[i] * inv_sum;  // normalized pmf
        }
        m_smallK = true;
    } else {
        if (m_pmf_small) {
            delete[] m_pmf_small;
            m_pmf_small = nullptr;
        }
        m_smallK = false;
    }

    // 2) Scale by K (Vose/Walker) and partition into small/large
    double* P = new double[K];
    for (int i = 0; i < K; ++i)
        P[i] = (p[i] * inv_sum) * static_cast<double>(K);

    int* S = new int[K];
    int* L = new int[K];
    int nS = 0, nL = 0;

    for (int i = K - 1; i >= 0; --i) {
        (P[i] < 1.0) ? (S[nS++] = i) : (L[nL++] = i);
    }

    // 3) Build alias table
    while (nS && nL) {
        const int a = S[--nS];
        const int g = L[--nL];

        m_prob[a]  = P[a];
        m_alias[a] = g;

        P[g] = (P[g] + P[a]) - 1.0;
        (P[g] < 1.0) ? (S[nS++] = g) : (L[nL++] = g);
    }

    // 4) Leftovers
    while (nL) {
        const int i = L[--nL];
        m_prob[i]  = 1.0;
        m_alias[i] = i;
    }
    while (nS) {
        const int i = S[--nS];
        m_prob[i]  = 1.0;
        m_alias[i] = i;
    }

    // 5) Pair table for the branchless alias step in rvalues():
    //    result = pair[2j + (f < cutoff[j])], i.e. alias[j] if f >= cutoff[j], else j.
    for (int i = 0; i < K; ++i) {
        m_aliasPair[2 * i]     = m_alias[i];
        m_aliasPair[2 * i + 1] = i;
    }

    delete[] P;
    delete[] S;
    delete[] L;
}

IntegerVector Finitization::rvalues(int no, bool allowNegative) {
    if (no < 0) {
        stop("'no' must be nonnegative.");
    }

    // The alias/ladder tables are built lazily, so that computing densities
    // for parameters outside the MFPS does not fail in the constructor.
    if (!m_probsSet) {
        setProbs(m_dprobs, allowNegative);
        m_probsSet = true;
    }

    const int K  = m_finitizationOrder + 1;
    const double* RESTRICT cutoff = m_prob;
    const int*    RESTRICT pair   = m_aliasPair;

    // Every element is written below, so the vector is not zero-filled first.
    IntegerVector out(no_init(no));
    int* RESTRICT p = out.begin();

    GetRNGstate();

#if defined(__APPLE__) && !defined(FIN_NO_LADDER)
    // ===== APPLE: small-K path with probability-ordered ladder =====
    if (K <= K_LADDER_MAX && m_pmf_small != nullptr) {
        // Copy pmf and indices into small local arrays
        alignas(64) double prob[8];
        alignas(64) int    idx[8];
        alignas(64) double cdf_ladder[8];

        for (int i = 0; i < K; ++i) {
            prob[i] = m_pmf_small[i];  // normalized pmf for state i
            idx[i]  = i;               // original support value
        }

        // Sort by decreasing probability (tiny insertion sort, K<=4)
        for (int i = 1; i < K; ++i) {
            double key_p = prob[i];
            int    key_i = idx[i];
            int j = i - 1;
            while (j >= 0 && prob[j] < key_p) {
                prob[j + 1] = prob[j];
                idx[j + 1]  = idx[j];
                --j;
            }
            prob[j + 1] = key_p;
            idx[j + 1]  = key_i;
        }

        // Build CDF in sorted order
        double acc = 0.0;
        for (int i = 0; i < K; ++i) {
            acc += prob[i];
            cdf_ladder[i] = acc;
        }
        cdf_ladder[K - 1] = 1.0; // enforce exact 1

#if defined(__GNUC__) || defined(__clang__)
#pragma GCC unroll 16
#endif
        for (int i = 0; i < no; ++i) {
            p[i] = sample_cdf_ladder_runtime(K, unif_rand(), cdf_ladder, idx);
        }

        PutRNGstate();
        return out;
    }
#endif

    // ===== General alias path for all other cases / platforms =====
    // The alias decision "f < cutoff[j] ? j : alias[j]" is taken by indexing the pair table
    // instead of branching. For skewed pmfs (e.g. Poisson with small theta) the outcome of
    // that comparison is unpredictable, and a branch was mispredicted on a large fraction of
    // draws; the index form costs the same for every pmf. The draws are identical to the
    // branching form: the same uniforms, the same float rounding of f and the same comparison.
    const double Kd = static_cast<double>(K);
    constexpr int UN = 16;
    const int nU = (no / UN) * UN;

    int t = 0;
    for (; t < nU; t += UN, p += UN) {

        double uK[UN];

        // 1) Generate uniforms scaled by K
#if defined(__GNUC__) || defined(__clang__)
#pragma GCC unroll 16
#endif
        for (int i = 0; i < UN; ++i) {
            uK[i] = unif_rand() * Kd;
        }

        // 2) Bucket j, fractional part f, branchless alias decision
#if defined(__GNUC__) || defined(__clang__)
#pragma GCC unroll 16
#endif
        for (int i = 0; i < UN; ++i) {
            const double   uki = uK[i];
            const uint32_t j   = (uint32_t)uki;              // floor for uki >= 0
            const float    f   = (float)(uki - (double)j);
            p[i] = pair[2 * j + ((double)f < cutoff[j])];
        }
    }

    for (int r = nU; r < no; ++r, ++p) {
        const double   uK = unif_rand() * Kd;
        const uint32_t j  = (uint32_t)uK;
        const double   f  = uK - (double)j;
        *p = pair[2 * j + (f < cutoff[j])];
    }

    PutRNGstate();
    return out;
}
ex Finitization::ntsf( ex pnb) {

    if(m_ntsfFirstTime) {
        m_ntsfSymb = series_to_poly(pnb.series(m_x == 0, m_finitizationOrder+1));
        m_ntsfFirstTime = false;
    }
    return m_ntsfSymb;
}

ex Finitization::pdf(ex ntsf, int x_val) {
    ex optheta = -m_paramSymb;
    ex pdf;
    if( x_val > 1 && m_cache.find(x_val-1) != m_cache.end()) {
        pdf = m_cache[x_val-1].diff(m_x, 1);
        m_cache.insert({x_val, pdf});
    }
    else {
        pdf = ntsf.diff(m_x, x_val);
        m_cache.insert({x_val, pdf});
    }

    pdf = pdf.subs(m_x == optheta) * pow(m_paramSymb, x_val) / factorial(x_val);
    return pdf;

}

ex Finitization::fin_pdfSymb(int x_val) {
    ex pdf_ = pdf(ntsf(ntsd_base(m_x, m_paramSymb)), x_val);
    return pdf_;
}


// Map the expression tree, turning numerics into doubles,
// and zeroing those strictly below machine epsilon.
GiNaC::ex map_double_and_zero_eps(const GiNaC::ex& e) {
    using namespace GiNaC;
    if (is_a<numeric>(e)) {
        const double d = ex_to<numeric>(e).to_double();
        if (std::fabs(d) < DBL_EPSILON)
            return numeric(DBL_EPSILON);      // exact zero
        return numeric(d);          // floating numeric from a double
    }
    return e.map(map_double_and_zero_eps);
}

string Finitization::pdfToString(int val, bool tolatex) {
    stringstream result;
    ex pdf_ = fin_pdfSymb(val);

    pdf_ = map_double_and_zero_eps(pdf_); // then ensure atoms are made from doubles

    if(tolatex)
        result << latex;
    result << pdf_;
    return result.str();
}


// Exact rational value of a double (a double is m * 2^e with an integer m of at most 53 bits),
// so that substituting the parameter does not limit the precision of the evaluation.
// The 53-bit mantissa is split into two parts of at most 27 and 26 bits, because 'long' has
// only 32 bits on Windows (a single 'long' would overflow there and corrupt the parameter).
static GiNaC::numeric exactRational(double x) {
    if (x == 0.0) return GiNaC::numeric(0);
    int e;
    const double frac = std::frexp(std::fabs(x), &e);       // |x| = frac * 2^e, 0.5 <= frac < 1
    const double m  = std::ldexp(frac, 53);                 // integer, 2^52 <= m < 2^53
    const double hi = std::floor(std::ldexp(m, -26));       // < 2^27
    const double lo = m - std::ldexp(hi, 26);               // < 2^26, exact
    const GiNaC::numeric mant = GiNaC::numeric(static_cast<int>(hi)) * GiNaC::numeric(1 << 26)
                              + GiNaC::numeric(static_cast<int>(lo));
    const GiNaC::numeric r = mant * GiNaC::numeric(2).power(GiNaC::numeric(e - 53));
    return x < 0 ? -r : r;
}

// Evaluates the symbolic pmf at x with the given number of significant digits. The parameter is
// substituted as a floating-point number with that precision; this is exact, because the double
// x has a 53-bit mantissa and the precision is at least 40 digits.
static double evalfDigits(const GiNaC::ex& pdf, const GiNaC::symbol& s, const GiNaC::numeric& x,
                          long digits) {
    GiNaC::Digits = digits;
    return GiNaC::ex_to<GiNaC::numeric>(GiNaC::evalf(pdf.subs(s == x.evalf()))).to_double();
}

double Finitization::fin_pdf(int val) {
    if(m_finish && val <= m_finitizationOrder)
        return m_dprobs[val];
    else {
        // The symbolic pmf contains large terms of alternating sign (e.g. theta^-9 for the
        // Logarithmic distribution), so for small theta the terms cancel almost completely,
        // and a fixed working precision leaves round-off noise that can exceed the true value.
        // The parameter is substituted as the exact rational value of the double, and the
        // expression is evaluated with increasing precision until two successive evaluations
        // agree to double precision. Small probabilities are therefore returned accurately
        // instead of being set to 0, and negative values signal a parameter outside the MFPS.
        const GiNaC::ex pdf_ = fin_pdfSymb(val);
        const GiNaC::numeric theta = exactRational(m_theta);
        const long oldDigits = GiNaC::Digits;
        const double tol = 4.0 * std::numeric_limits<double>::epsilon();
        double result;
        try {
            double prev = evalfDigits(pdf_, m_paramSymb, theta, 40);
            result = prev;
            for (long digits = 80; digits <= 5120; digits *= 2) {
                result = evalfDigits(pdf_, m_paramSymb, theta, digits);
                // Two exact zeros are not taken as agreement: near-total cancellation can
                // give exactly 0 at low precision. A probability that is exactly 0 for this
                // parameter (only the polynomial families can have one, and there the
                // expression is an exact rational) is confirmed at the highest precision.
                if (result != 0.0 && std::abs(result - prev) <= tol * std::abs(result))
                    break;
                prev = result;
            }
        } catch (...) {
            GiNaC::Digits = oldDigits;
            throw;
        }
        GiNaC::Digits = oldDigits;
        return result;
    }
}

