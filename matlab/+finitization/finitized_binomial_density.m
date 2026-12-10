function s = finitized_binomial_density(n, N, varargin)
%FINITIZED_BINOMIAL_DENSITY Symbolic pmf of the finitized binomial distribution.
%   S = finitization.finitized_binomial_density(n, N) returns, as text, the pmf of the
%   finitized binomial distribution of order n written as a polynomial in
%   the parameter, exactly as printed by R. Optional name-value arguments:
%   'val', 'latex'. Alias: finitization.printFinitizedBinomialDensity (which also prints).
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function printFinitizedBinomialDensity.

s = pycall('finitized_binomial_density', {n, N}, varargin{:});
end
