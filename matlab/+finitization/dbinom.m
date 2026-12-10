function T = dbinom(n, p, N, varargin)
%DBINOM Probability mass function of the finitized binomial distribution.
%   T = finitization.dbinom(n, p, N) returns a table with variables val and
%   prob for the values 0..n of the finitized binomial distribution of order n.
%   p is the success probability; N is the number of trials of the parent binomial.
%
%   T = finitization.dbinom(..., NAME, VALUE) accepts the optional arguments
%   'val', 'log', 'check_mfps' of the R function. Example:
%       T = finitization.dbinom(4, 0.1, 8, 'val', [1 2]);
%
%   Computation is done by the R package finitization, reached through the
%   Python package finitization (see matlab/README.md); results are
%   identical to those of the R function dbinom.

T = pycall('dbinom', {n, p, N}, varargin{:});
end
