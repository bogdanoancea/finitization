"""Tests for finitization.matlab_bridge, the entry point of the MATLAB
interface. Arguments are given the way MATLAB passes them (doubles for
integers, lists for vectors) and results must equal the Python API's."""

import array

import numpy as np
import pytest

import finitization as fin
from finitization import matlab_bridge as mb


def test_table_result():
    res = mb.call("dpois", [4.0, 0.5], {"val": [1.0, 3.0], "log": True})
    assert res["kind"] == "table"
    assert res["columns"] == ["val", "prob"]
    assert all(isinstance(d, array.array) for d in res["data"])
    ref = fin.dpois(4, 0.5, val=[1, 3], log=True)
    np.testing.assert_array_equal(np.array(res["data"][0]), ref["val"])
    np.testing.assert_array_equal(np.array(res["data"][1]), ref["prob"])
    assert res["warnings"] == []


def test_cdf_upper_tail_and_all_families():
    for name, args in [("ppois", [4.0, 0.4]), ("pbinom", [4.0, 0.1, 8.0]),
                       ("pnegbinom", [4.0, 0.1, 3.0]), ("plog", [4.0, 0.2])]:
        res = mb.call(name, args, {"lower_tail": False})
        ref = getattr(fin, name)(*[int(args[0])] + args[1:], lower_tail=False)
        np.testing.assert_array_equal(np.array(res["data"][1]), ref["cdf"])


def test_array_results():
    res = mb.call("qbinom", [4.0, 0.1, 8.0, [0.5, 0.9]])
    assert res["kind"] == "array"
    np.testing.assert_array_equal(np.array(res["data"]),
                                  fin.qbinom(4, 0.1, 8, [0.5, 0.9]))
    res = mb.call("get_negative_binomial_mfps", [4.0, 3.0])
    np.testing.assert_array_equal(np.array(res["data"]),
                                  fin.get_negative_binomial_mfps(4, 3))


def test_random_draws_match_seed():
    assert mb.call("set_seed", [123.0])["kind"] == "none"
    a = np.array(mb.call("rlog", [4.0, 0.2, 50.0])["data"])
    fin.set_seed(123)
    np.testing.assert_array_equal(a, fin.rlog(4, 0.2, 50))


def test_text_and_version():
    res = mb.call("finitized_poisson_density", [3.0])
    # GiNaC may order the terms differently from call to call, so compare
    # the layout rather than the exact string.
    assert res["kind"] == "text"
    ref = fin.finitized_poisson_density(3)
    assert res["data"].splitlines()[0] == ref.splitlines()[0]
    assert len(res["data"].splitlines()) == len(ref.splitlines())
    assert mb.call("r_version")["data"] == fin.r_version()


def test_none_val_and_errors():
    res = mb.call("dpois", [4.0, 0.5], {"val": None})
    assert len(res["data"][0]) == 5
    with pytest.raises(fin.FinitizationError):
        mb.call("dpois", [4.0, 5.0])          # outside the MFPS
    with pytest.raises(fin.FinitizationError):
        mb.call("system", ["ls"])             # not a finitization function
