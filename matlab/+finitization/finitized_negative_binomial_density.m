function s = finitized_negative_binomial_density(n, k, varargin)
%FINITIZED_NEGATIVE_BINOMIAL_DENSITY Symbolic pmf of the finitized negative binomial distribution.
%   S = finitization.finitized_negative_binomial_density(n, k) returns, as text, the pmf of the
%   finitized negative binomial distribution of order n written as a polynomial in
%   the parameter, exactly as printed by R. Optional name-value arguments:
%   'val', 'latex'. Alias: finitization.printFinitizedNegativeBinomialDensity (which also prints).
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function printFinitizedNegativeBinomialDensity.

s = pycall('finitized_negative_binomial_density', {n, k}, varargin{:});
end
