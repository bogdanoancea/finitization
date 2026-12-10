function b = get_logarithmic_mfps(n)
%GET_LOGARITHMIC_MFPS Maximum feasible parameter space of the finitized logarithmic distribution.
%   B = finitization.get_logarithmic_mfps(n) returns the column vector [lower; upper]
%   with the bounds of the MFPS for order n. Alias: finitization.getLogarithmicMFPS.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function getLogarithmicMFPS.

b = pycall('get_logarithmic_mfps', {n});
end
