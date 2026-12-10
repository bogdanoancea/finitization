function x = qnegbinom(n, q, k, p, varargin)
%QNEGBINOM Quantile function of the finitized negative binomial distribution.
%   X = finitization.qnegbinom(n, q, k, P) returns a column vector with
%   the quantiles of the finitized negative binomial distribution of order n at the
%   probabilities P. Optional name-value arguments: 'lower_tail',
%   'log_p', 'check_mfps'.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function qnegbinom.

x = pycall('qnegbinom', {n, q, k, p}, varargin{:});
end
