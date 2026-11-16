function cspice_furnsh(file)
%CSPICE_FURNSH  Load kernels into PEPPER's default instance (MICE-compatible).
%   cspice_furnsh(file): file is a char vector, char matrix, cellstr or string array.
pepper_mex('furnsh', uint64(0), convertStringsToChars(file), -1);
end
