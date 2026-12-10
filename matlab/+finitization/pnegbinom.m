function T = pnegbinom(n, q, k, varargin)
%PNEGBINOM Cumulative distribution function of the finitized negative binomial distribution.
%   T = finitization.pnegbinom(n, q, k) returns a table with variables val and
%   cdf for the values 0..n of the finitized negative binomial distribution of order n.
%   q is the parameter of the negative binomial; k is the number of successes.
%
%   T = finitization.pnegbinom(..., NAME, VALUE) accepts the optional arguments
%   'val', 'lower_tail', 'log_p', 'check_mfps' of the R function (lower.tail and log.p may also be
%   spelled with a dot). Example:
%       T = finitization.pnegbinom(4, 0.1, 3, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function pnegbinom.

T = pycall('pnegbinom', {n, q, k}, varargin{:});
end
