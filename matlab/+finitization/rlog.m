function x = rlog(n, theta, no, varargin)
%RLOG Random variates from the finitized logarithmic distribution.
%   X = finitization.rlog(n, theta, NO) returns a column vector of NO draws
%   from the finitized logarithmic distribution of order n. Optional
%   name-value argument: 'check_mfps'.
%
%   Draws use R's random number generator: finitization.set_seed(S) gives
%   the same draws as set.seed(S) in R. MATLAB's rng has no effect.
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function rlog.

x = pycall('rlog', {n, theta, no}, varargin{:});
end
