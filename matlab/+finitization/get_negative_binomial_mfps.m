function b = get_negative_binomial_mfps(n, k)
%GET_NEGATIVE_BINOMIAL_MFPS Maximum feasible parameter space of the finitized negative binomial distribution.
%   B = finitization.get_negative_binomial_mfps(n, k) returns the column vector [lower; upper]
%   with the bounds of the MFPS for order n. Alias: finitization.getNegativeBinomialMFPS.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function getNegativeBinomialMFPS.

b = pycall('get_negative_binomial_mfps', {n, k});
end
