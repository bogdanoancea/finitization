function b = get_binomial_mfps(n, N)
%GET_BINOMIAL_MFPS Maximum feasible parameter space of the finitized binomial distribution.
%   B = finitization.get_binomial_mfps(n, N) returns the column vector [lower; upper]
%   with the bounds of the MFPS for order n. Alias: finitization.getBinomialMFPS.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function getBinomialMFPS.

b = pycall('get_binomial_mfps', {n, N});
end
