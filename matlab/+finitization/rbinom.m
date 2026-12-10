function x = rbinom(n, p, N, no, varargin)
%RBINOM Random variates from the finitized binomial distribution.
%   X = finitization.rbinom(n, p, N, NO) returns a column vector of NO draws
%   from the finitized binomial distribution of order n. Optional
%   name-value argument: 'check_mfps'.
%
%   Draws use R's random number generator: finitization.set_seed(S) gives
%   the same draws as set.seed(S) in R. MATLAB's rng has no effect.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function rbinom.

x = pycall('rbinom', {n, p, N, no}, varargin{:});
end
