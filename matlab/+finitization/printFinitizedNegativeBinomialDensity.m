function s = printFinitizedNegativeBinomialDensity(n, k, varargin)
%PRINTFINITIZEDNEGATIVEBINOMIALDENSITY Print the symbolic pmf of the finitized negative binomial distribution (R name).
%   Prints the text returned by finitization.finitized_negative_binomial_density; returns it if
%   an output is requested.
txt = finitization.finitized_negative_binomial_density(n, k, varargin{:});
if nargout > 0
    s = txt;
else
    fprintf('%s\n', txt);
end
end
