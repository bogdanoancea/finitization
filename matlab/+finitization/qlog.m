function x = qlog(n, theta, p, varargin)
%QLOG Quantile function of the finitized logarithmic distribution.
%   X = finitization.qlog(n, theta, P) returns a column vector with
%   the quantiles of the finitized logarithmic distribution of order n at the
%   probabilities P. Optional name-value arguments: 'lower_tail',
%   'log_p', 'check_mfps'.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function qlog.

x = pycall('qlog', {n, theta, p}, varargin{:});
end
