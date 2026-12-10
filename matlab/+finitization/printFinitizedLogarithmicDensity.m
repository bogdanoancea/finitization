function s = printFinitizedLogarithmicDensity(n, varargin)
%PRINTFINITIZEDLOGARITHMICDENSITY Print the symbolic pmf of the finitized logarithmic distribution (R name).
%   Prints the text returned by finitization.finitized_logarithmic_density; returns it if
%   an output is requested.
txt = finitization.finitized_logarithmic_density(n, varargin{:});
if nargout > 0
    s = txt;
else
    fprintf('%s\n', txt);
end
end
