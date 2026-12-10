function T = dpois(n, theta, varargin)
%DPOIS Probability mass function of the finitized Poisson distribution.
%   T = finitization.dpois(n, theta) returns a table with variables val and
%   prob for the values 0..n of the finitized Poisson distribution of order n.
%   theta is the Poisson parameter.
%
%   T = finitization.dpois(..., NAME, VALUE) accepts the optional arguments
%   'val', 'log', 'check_mfps' of the R function. Example:
%       T = finitization.dpois(4, 0.5, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function dpois.

T = pycall('dpois', {n, theta}, varargin{:});
end
