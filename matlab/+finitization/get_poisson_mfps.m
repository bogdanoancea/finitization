function b = get_poisson_mfps(n)
%GET_POISSON_MFPS Maximum feasible parameter space of the finitized Poisson distribution.
%   B = finitization.get_poisson_mfps(n) returns the column vector [lower; upper]
%   with the bounds of the MFPS for order n. Alias: finitization.getPoissonMFPS.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function getPoissonMFPS.

b = pycall('get_poisson_mfps', {n});
end
