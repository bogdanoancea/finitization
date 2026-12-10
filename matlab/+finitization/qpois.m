function x = qpois(n, theta, p, varargin)
%QPOIS Quantile function of the finitized Poisson distribution.
%   X = finitization.qpois(n, theta, P) returns a column vector with
%   the quantiles of the finitized Poisson distribution of order n at the
%   probabilities P. Optional name-value arguments: 'lower_tail',
%   'log_p', 'check_mfps'.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function qpois.

x = pycall('qpois', {n, theta, p}, varargin{:});
end
