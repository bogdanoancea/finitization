"""Tests for the Python interface. They check that every function returns
exactly what the R package returns (the wrapper must not change results),
plus a few basic properties of the distributions."""

import numpy as np
import pytest
import rpy2.robjects as ro

import finitization as fin

R = ro.r
R("suppressMessages(requireNamespace('finitization'))")

CASES = [
    # (family, python params, R param string, MFPS getter args)
    ("pois", dict(theta=0.4), "theta = 0.4", ()),
    ("binom", dict(p=0.1, N=8), "p = 0.1, N = 8", (8,)),
    ("negbinom", dict(q=0.1, k=3), "q = 0.1, k = 3", (3,)),
    ("log", dict(theta=0.2), "theta = 0.2", ()),
]
MFPS = {"pois": fin.get_poisson_mfps, "binom": fin.get_binomial_mfps,
        "negbinom": fin.get_negative_binomial_mfps,
        "log": fin.get_logarithmic_mfps}
QARG = {"pois": "p", "binom": "prob", "negbinom": "p", "log": "p"}
N_ORDER = 4


def fn(prefix, fam):
    return getattr(fin, prefix + fam)


def rcall(expr):
    return np.asarray(R(f"finitization::{expr}"))


@pytest.mark.parametrize("fam,par,rpar,margs", CASES)
def test_pmf_matches_r(fam, par, rpar, margs):
    py = fn("d", fam)(N_ORDER, **par)
    r = rcall(f"d{fam}({N_ORDER}, {rpar})$prob")
    assert list(py.columns) == ["val", "prob"]
    np.testing.assert_array_equal(py["val"].to_numpy(), np.arange(N_ORDER + 1))
    np.testing.assert_allclose(py["prob"].to_numpy(), r, rtol=0, atol=0)
    assert py["prob"].sum() == pytest.approx(1.0, abs=1e-12)


@pytest.mark.parametrize("fam,par,rpar,margs", CASES)
def test_log_pmf_and_subset(fam, par, rpar, margs):
    full = fn("d", fam)(N_ORDER, **par)["prob"].to_numpy()
    sub = fn("d", fam)(N_ORDER, **par, val=[1, 3], log=True)
    np.testing.assert_allclose(np.exp(sub["prob"].to_numpy()), full[[1, 3]])


@pytest.mark.parametrize("fam,par,rpar,margs", CASES)
def test_cdf_matches_r(fam, par, rpar, margs):
    py = fn("p", fam)(N_ORDER, **par)
    r = rcall(f"p{fam}({N_ORDER}, {rpar})$cdf")
    np.testing.assert_allclose(py["cdf"].to_numpy(), r, rtol=0, atol=0)
    pmf = fn("d", fam)(N_ORDER, **par)["prob"].to_numpy()
    np.testing.assert_allclose(py["cdf"].to_numpy(), np.cumsum(pmf), atol=1e-12)
    upper = fn("p", fam)(N_ORDER, **par, val=[2], lower_tail=False)["cdf"][0]
    assert upper == pytest.approx(1 - py["cdf"][2], abs=1e-12)


@pytest.mark.parametrize("fam,par,rpar,margs", CASES)
def test_quantile_matches_r(fam, par, rpar, margs):
    probs = [0.05, 0.5, 0.9, 0.999]
    py = fn("q", fam)(N_ORDER, **par, **{QARG[fam]: probs})
    r = rcall(f"q{fam}({N_ORDER}, {rpar}, {QARG[fam]} = c(0.05, 0.5, 0.9, 0.999))")
    assert py.dtype.kind == "i"
    np.testing.assert_array_equal(py, r)


@pytest.mark.parametrize("fam,par,rpar,margs", CASES)
def test_random_matches_r_with_same_seed(fam, par, rpar, margs):
    fin.set_seed(2027)
    py = fn("r", fam)(N_ORDER, **par, no=500)
    r = np.asarray(R(f"set.seed(2027); finitization::r{fam}({N_ORDER}, {rpar}, no = 500)"))
    assert py.dtype.kind == "i" and py.shape == (500,)
    np.testing.assert_array_equal(py, r)
    assert py.min() >= 0 and py.max() <= N_ORDER


@pytest.mark.parametrize("fam,par,rpar,margs", CASES)
def test_mfps_matches_r(fam, par, rpar, margs):
    getter = MFPS[fam]
    py = getter(N_ORDER, *margs)
    rfun = {"pois": "getPoissonMFPS", "binom": "getBinomialMFPS",
            "negbinom": "getNegativeBinomialMFPS",
            "log": "getLogarithmicMFPS"}[fam]
    rargs = ", ".join(str(a) for a in (N_ORDER, *margs))
    np.testing.assert_allclose(py, rcall(f"{rfun}({rargs})"), rtol=0, atol=0)
    assert py.shape == (2,) and py[0] <= py[1]


def test_r_style_aliases():
    np.testing.assert_array_equal(fin.getPoissonMFPS(3), fin.get_poisson_mfps(3))
    assert fin.printFinitizedPoissonDensity is fin.finitized_poisson_density


def test_known_values():
    np.testing.assert_allclose(fin.get_poisson_mfps(3), [0.0, 1.0])
    np.testing.assert_allclose(fin.get_binomial_mfps(3, 5), [0.0, 1 / 3])
    np.testing.assert_allclose(fin.dpois(3, 0.5)["prob"],
                               [29 / 48, 5 / 16, 1 / 16, 1 / 48])


def test_symbolic_density():
    txt = fin.finitized_poisson_density(3)
    assert txt.splitlines()[0].split() == ["X", "pdf"]
    assert len(txt.splitlines()) == 5 and "theta" in txt


def test_errors_are_python_exceptions():
    with pytest.raises(fin.FinitizationError, match="theta"):
        fin.dpois(3, 2.0)
    with pytest.raises(fin.FinitizationError):
        fin.rpois(3, 0.5, no=-1)
    with pytest.raises(fin.FinitizationError, match="integer"):
        fin.rpois(3.5, 0.5, no=10)


def test_check_mfps_flag():
    lo, hi = fin.get_negative_binomial_mfps(4, 3)
    q = hi * 1.05  # just outside the MFPS: some probabilities are negative
    with pytest.raises(fin.FinitizationError, match="MFPS"):
        fin.dnegbinom(4, q, 3)
    with pytest.warns(RuntimeWarning, match="not a probability distribution"):
        out = fin.dnegbinom(4, q, 3, check_mfps=False)
    assert len(out) == 5 and out["prob"].min() < 0
