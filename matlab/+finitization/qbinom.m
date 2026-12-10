function x = qbinom(n, p, N, prob, varargin)
%QBINOM Quantile function of the finitized binomial distribution.
%   X = finitization.qbinom(n, p, N, PROB) returns a column vector with
%   the quantiles of the finitized binomial distribution of order n at the
%   probabilities PROB. Optional name-value arguments: 'lower_tail',
%   'log_p', 'check_mfps'.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function qbinom.

x = pycall('qbinom', {n, p, N, prob}, varargin{:});
end
