function T = dlog(n, theta, varargin)
%DLOG Probability mass function of the finitized logarithmic distribution.
%   T = finitization.dlog(n, theta) returns a table with variables val and
%   prob for the values 0..n of the finitized logarithmic distribution of order n.
%   theta is the logarithmic-series parameter.
%
%   T = finitization.dlog(..., NAME, VALUE) accepts the optional arguments
%   'val', 'log', 'check_mfps' of the R function. Example:
%       T = finitization.dlog(4, 0.2, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function dlog.

T = pycall('dlog', {n, theta}, varargin{:});
end
