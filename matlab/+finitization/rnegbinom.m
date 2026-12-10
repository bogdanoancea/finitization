function x = rnegbinom(n, q, k, no, varargin)
%RNEGBINOM Random variates from the finitized negative binomial distribution.
%   X = finitization.rnegbinom(n, q, k, NO) returns a column vector of NO draws
%   from the finitized negative binomial distribution of order n. Optional
%   name-value argument: 'check_mfps'.
%
%   Draws use R's random number generator: finitization.set_seed(S) gives
%   the same draws as set.seed(S) in R. MATLAB's rng has no effect.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function rnegbinom.

x = pycall('rnegbinom', {n, q, k, no}, varargin{:});
end
