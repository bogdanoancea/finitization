function s = printFinitizedPoissonDensity(n, varargin)
%PRINTFINITIZEDPOISSONDENSITY Print the symbolic pmf of the finitized Poisson distribution (R name).
%   Prints the text returned by finitization.finitized_poisson_density; returns it if
%   an output is requested.
txt = finitization.finitized_poisson_density(n, varargin{:});
if nargout > 0
    s = txt;
else
    fprintf('%s\n', txt);
end
end
