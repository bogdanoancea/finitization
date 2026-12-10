function s = finitized_logarithmic_density(n, varargin)
%FINITIZED_LOGARITHMIC_DENSITY Symbolic pmf of the finitized logarithmic distribution.
%   S = finitization.finitized_logarithmic_density(n) returns, as text, the pmf of the
%   finitized logarithmic distribution of order n written as a polynomial in
%   the parameter, exactly as printed by R. Optional name-value arguments:
%   'val', 'latex'. Alias: finitization.printFinitizedLogarithmicDensity (which also prints).
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function printFinitizedLogarithmicDensity.

s = pycall('finitized_logarithmic_density', {n}, varargin{:});
end
