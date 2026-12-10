function set_seed(seed)
%SET_SEED Seed R's random number generator used by the r* functions.
%   finitization.set_seed(S) is equivalent to set.seed(S) in R, so the
%   draws that follow are identical to those obtained in R.
pycall('set_seed', {seed});
end
