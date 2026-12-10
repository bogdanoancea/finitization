function T = plog(n, theta, varargin)
%PLOG Cumulative distribution function of the finitized logarithmic distribution.
%   T = finitization.plog(n, theta) returns a table with variables val and
%   cdf for the values 0..n of the finitized logarithmic distribution of order n.
%   theta is the logarithmic-series parameter.
%
%   T = finitization.plog(..., NAME, VALUE) accepts the optional arguments
%   'val', 'lower_tail', 'log_p', 'check_mfps' of the R function (lower.tail and log.p may also be
%   spelled with a dot). Example:
%       T = finitization.plog(4, 0.2, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function plog.

T = pycall('plog', {n, theta}, varargin{:});
end
