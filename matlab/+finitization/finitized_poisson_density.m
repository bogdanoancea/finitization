function s = finitized_poisson_density(n, varargin)
%FINITIZED_POISSON_DENSITY Symbolic pmf of the finitized Poisson distribution.
%   S = finitization.finitized_poisson_density(n) returns, as text, the pmf of the
%   finitized Poisson distribution of order n written as a polynomial in
%   the parameter, exactly as printed by R. Optional name-value arguments:
%   'val', 'latex'. Alias: finitization.printFinitizedPoissonDensity (which also prints).
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function printFinitizedPoissonDensity.

s = pycall('finitized_poisson_density', {n}, varargin{:});
end
