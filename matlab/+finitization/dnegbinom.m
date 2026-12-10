function T = dnegbinom(n, q, k, varargin)
%DNEGBINOM Probability mass function of the finitized negative binomial distribution.
%   T = finitization.dnegbinom(n, q, k) returns a table with variables val and
%   prob for the values 0..n of the finitized negative binomial distribution of order n.
%   q is the parameter of the negative binomial; k is the number of successes.
%
%   T = finitization.dnegbinom(..., NAME, VALUE) accepts the optional arguments
%   'val', 'log', 'check_mfps' of the R function. Example:
%       T = finitization.dnegbinom(4, 0.1, 3, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function dnegbinom.

T = pycall('dnegbinom', {n, q, k}, varargin{:});
end
