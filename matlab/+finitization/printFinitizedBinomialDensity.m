function s = printFinitizedBinomialDensity(n, N, varargin)
%PRINTFINITIZEDBINOMIALDENSITY Print the symbolic pmf of the finitized binomial distribution (R name).
%   Prints the text returned by finitization.finitized_binomial_density; returns it if
%   an output is requested.
txt = finitization.finitized_binomial_density(n, N, varargin{:});
if nargout > 0
    s = txt;
else
    fprintf('%s\n', txt);
end
end
