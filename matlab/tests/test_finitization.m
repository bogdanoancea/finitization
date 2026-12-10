function tests = test_finitization
%TEST_FINITIZATION Tests of the MATLAB interface.
%   Run from the matlab/ folder with
%       results = runtests('tests/test_finitization.m')
%   Reference values were computed with the R package finitization.
tests = functiontests(localfunctions);
end

function setupOnce(~)
addpath(fileparts(fileparts(mfilename('fullpath'))));
end

function test_pmf_values(tc)
T = finitization.dpois(4, 0.5);
verifyClass(tc, T, 'table');
verifyEqual(tc, T.Properties.VariableNames, {'val', 'prob'});
verifyEqual(tc, T.val, (0:4).');
verifyEqual(tc, T.prob, [0.6067708333333334; 0.3020833333333333; ...
    0.078125; 0.010416666666666666; 0.0026041666666666665], 'AbsTol', 1e-15);
T = finitization.dnegbinom(4, 0.1, 3);
verifyEqual(tc, T.prob, [0.7293095564700502; 0.2171925011431184; ...
    0.0466392318244170; 0.0045724737082762; 0.0022862368541381], 'AbsTol', 1e-15);
end

function test_optional_arguments(tc)
full = finitization.dpois(4, 0.5);
sub = finitization.dpois(4, 0.5, 'val', [1 3], 'log', true);
verifyEqual(tc, exp(sub.prob), full.prob([2 4]), 'RelTol', 1e-14);
up1 = finitization.ppois(4, 0.5, 'val', 2, 'lower_tail', false);
up2 = finitization.ppois(4, 0.5, 'val', 2, 'lower.tail', false);
verifyEqual(tc, up1.cdf, up2.cdf);
verifyEqual(tc, up1.cdf, sum(full.prob(4:5)), 'AbsTol', 1e-14);
end

function test_cdf_all_families(tc)
cdfs = {finitization.ppois(4, 0.4), finitization.pbinom(4, 0.1, 8), ...
        finitization.pnegbinom(4, 0.1, 3), finitization.plog(4, 0.2)};
for i = 1:numel(cdfs)
    verifyEqual(tc, cdfs{i}.cdf(end), 1, 'AbsTol', 1e-12);
    verifyTrue(tc, all(diff(cdfs{i}.cdf) >= 0));
end
end

function test_quantiles_and_mfps(tc)
verifyEqual(tc, finitization.qbinom(4, 0.1, 8, [0.5 0.9 0.99]), [1; 2; 3]);
verifyEqual(tc, finitization.get_poisson_mfps(4), [0; 1]);
verifyEqual(tc, finitization.getPoissonMFPS(4), [0; 1]);
b = finitization.get_logarithmic_mfps(4);
verifySize(tc, b, [2 1]);
end

function test_random_draws_same_as_R(tc)
finitization.set_seed(123);
x = finitization.rpois(4, 0.5, 10);
verifyEqual(tc, x, [0; 1; 0; 1; 2; 0; 0; 1; 0; 0]);   % set.seed(123) in R
finitization.set_seed(1);
a = finitization.rlog(4, 0.2, 100);
finitization.set_seed(1);
verifyEqual(tc, finitization.rlog(4, 0.2, 100), a);
end

function test_symbolic_density(tc)
s = finitization.finitized_poisson_density(3);
verifyClass(tc, s, 'char');
verifyTrue(tc, contains(s, 'theta'));
verifyEqual(tc, numel(splitlines(s)), 5);   % header + values 0..3
end

function test_errors(tc)
verifyError(tc, @() finitization.dpois(4, 5), 'finitization:RError');
verifyError(tc, @() finitization.dpois(4, 0.5, 'val'), 'finitization:args');
verifyError(tc, @() finitization.dpois(4, 0.5, 'nosuch', 1), 'finitization:RError');
end

function test_warnings(tc)
% Outside the MFPS with check_mfps = false, R warns instead of stopping.
T = verifyWarning(tc, @() finitization.dbinom(4, 0.9, 8, 'check_mfps', false), ...
    'finitization:RWarning');
verifyClass(tc, T, 'table');
end
