function v = r_version()
%R_VERSION Version of the R package finitization that does the computation.
v = pycall('r_version', {});
end
