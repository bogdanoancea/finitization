"""Short example: finitized Poisson distribution from Python.

Run with:  python examples/example.py
"""

import numpy as np

import finitization as fin

n, theta = 4, 0.5
print("R package finitization", fin.r_version())

# 1. Maximum feasible parameter space of the order-4 finitized Poisson
lo, hi = fin.get_poisson_mfps(n)
print(f"MFPS for n = {n}: [{lo:.6f}, {hi:.6f}]")

# 2. Exact pmf and cdf (pandas DataFrames, as in R)
pmf = fin.dpois(n, theta)
cdf = fin.ppois(n, theta)
print(pmf.assign(cdf=cdf["cdf"]))

# 3. Quantiles
print("quantiles at 0.5, 0.9, 0.99:", fin.qpois(n, theta, p=[0.5, 0.9, 0.99]))

# 4. Random variates; the same seed gives the same draws as in R
fin.set_seed(123)
x = fin.rpois(n, theta, no=100_000)
freq = np.bincount(x, minlength=n + 1) / x.size
print("empirical vs exact pmf:")
for v, (f, p) in enumerate(zip(freq, pmf["prob"])):
    print(f"  P(X={v}): {f:.4f}  {p:.4f}")
print(f"sample mean {x.mean():.4f}, theta {theta}")

# 5. The finitized pmf as a polynomial in theta
print(fin.finitized_poisson_density(n))
