function T = ppois(n, theta, varargin)
%PPOIS Cumulative distribution function of the finitized Poisson distribution.
%   T = finitization.ppois(n, theta) returns a table with variables val and
%   cdf for the values 0..n of the finitized Poisson distribution of order n.
%   theta is the Poisson parameter.
%
%   T = finitization.ppois(..., NAME, VALUE) accepts the optional arguments
%   'val', 'lower_tail', 'log_p', 'check_mfps' of the R function (lower.tail and log.p may also be
%   spelled with a dot). Example:
%       T = finitization.ppois(4, 0.5, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function ppois.

T = pycall('ppois', {n, theta}, varargin{:});
end
