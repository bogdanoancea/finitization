function T = pbinom(n, p, N, varargin)
%PBINOM Cumulative distribution function of the finitized binomial distribution.
%   T = finitization.pbinom(n, p, N) returns a table with variables val and
%   cdf for the values 0..n of the finitized binomial distribution of order n.
%   p is the success probability; N is the number of trials of the parent binomial.
%
%   T = finitization.pbinom(..., NAME, VALUE) accepts the optional arguments
%   'val', 'lower_tail', 'log_p', 'check_mfps' of the R function (lower.tail and log.p may also be
%   spelled with a dot). Example:
%       T = finitization.pbinom(4, 0.1, 8, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function pbinom.

T = pycall('pbinom', {n, p, N}, varargin{:});
end
