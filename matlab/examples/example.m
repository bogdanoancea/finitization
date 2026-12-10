%EXAMPLE Finitized Poisson distribution from MATLAB.
%   Run from the matlab/ folder:  run examples/example.m
addpath(fileparts(fileparts(mfilename('fullpath'))));

n = 4; theta = 0.5;
fprintf('R package finitization %s\n', finitization.r_version());

% 1. Maximum feasible parameter space of the order-4 finitized Poisson
b = finitization.get_poisson_mfps(n);
fprintf('MFPS for n = %d: [%.6f, %.6f]\n', n, b(1), b(2));

% 2. Exact pmf and cdf (MATLAB tables, as the R data frames)
pmf = finitization.dpois(n, theta);
cdf = finitization.ppois(n, theta);
pmf.cdf = cdf.cdf;
disp(pmf)

% 3. Quantiles
disp(finitization.qpois(n, theta, [0.5 0.9 0.99]).')

% 4. Random variates; the same seed gives the same draws as in R
finitization.set_seed(123);
x = finitization.rpois(n, theta, 1e5);
freq = histcounts(x, -0.5:1:n + 0.5).' / numel(x);
disp(table((0:n).', freq, pmf.prob, 'VariableNames', {'val', 'empirical', 'exact'}))
fprintf('sample mean %.4f, theta %.4f\n', mean(x), theta);

% 5. The finitized pmf as a polynomial in theta
finitization.printFinitizedPoissonDensity(n);
