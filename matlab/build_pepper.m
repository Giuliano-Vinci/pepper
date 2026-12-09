function build_pepper(opts)
%BUILD_PEPPER  Build PEPPER's MEX file (pepper_mex) for MATLAB.
%
%   build_pepper()                  build the library with fpm, then the MEX file
%   build_pepper('Fpm', path)       fpm's executable (default: fpm on the PATH)
%   build_pepper('SkipLibrary', true)   only the MEX file (library already built)
%
%   The library and the MEX file are compiled with the same compilers: the C
%   compiler selected for MEX (mex -setup C; on Windows the MinGW64 support
%   package, whose gfortran is then used) and its gfortran. The Fortran
%   runtime is linked statically on Windows, so pepper_mex needs no DLLs.
%
%   The library goes to build/matlab/libpepper.a, the MEX file to matlab/.

arguments
    opts.Fpm (1,:) char = 'fpm'
    opts.SkipLibrary (1,1) logical = false
end

here = fileparts(mfilename('fullpath'));
root = fileparts(here);
lib = fullfile(root, 'build', 'matlab', 'libpepper.a');

cc = mex.getCompilerConfigurations('C', 'Selected');
if isempty(cc)
    error('PEPPER:build', 'No C compiler for MEX: run "mex -setup C" first.');
end
if ispc
    if ~contains(cc.Name, 'MinGW')
        error('PEPPER:build', ['PEPPER needs the MinGW64 compiler for MEX on Windows ' ...
            '(MATLAB Support for MinGW-w64): "mex -setup C" and select it.']);
    end
    bin = fullfile(cc.Location, 'bin');
    fc = fullfile(bin, 'gfortran.exe');
    ar = fullfile(bin, 'ar.exe');
    % fpm and the compilers must find MinGW's tools (as, ld) first
    oldpath = getenv('PATH');
    setenv('PATH', [bin pathsep oldpath]);
    restore = onCleanup(@() setenv('PATH', oldpath));
else
    fc = 'gfortran';
    ar = 'ar';
end

if ~opts.SkipLibrary
    fprintf('Building the library (fpm, release profile, %s)...\n', fc);
    % fpm's own archive step fails on Windows (the command line of 160
    % objects is too long), so the objects are archived below.
    % Elsewhere the objects go into a shared object (the MEX file): -fPIC.
    cdcmd = 'cd';
    flag = '--flag "-fPIC"';
    if ispc, cdcmd = 'cd /d'; flag = ''; end
    cmd = sprintf('%s "%s" && "%s" build --profile release --compiler "%s" --archiver "%s" %s', ...
                  cdcmd, root, opts.Fpm, fc, ar, flag);
    status = system(cmd);
    if ispc
        fprintf(['(fpm''s errors about libpepper.a and "The command line is too long" ' ...
                 'are expected on Windows: the library is archived next.)\n']);
    end
    objs = library_objects(root);
    if isempty(objs)
        error('PEPPER:build', 'fpm built no objects (status %d).', status);
    end
    if ~isfolder(fileparts(lib)), mkdir(fileparts(lib)); end
    if isfile(lib), delete(lib); end
    rsp = [lib '.rsp'];
    writelines(strrep(objs, '\', '/'), rsp);
    [status, out] = system(sprintf('"%s" rcs "%s" @"%s"', ar, lib, rsp));
    if status ~= 0
        error('PEPPER:build', 'ar failed:\n%s', out);
    end
    fprintf('%s: %d objects\n', lib, numel(objs));
end

if ~isfile(lib)
    error('PEPPER:build', 'No library: %s (build without SkipLibrary).', lib);
end

% The Fortran runtime: static on Windows (no DLLs to ship), shared elsewhere
% (static archives are not compiled for shared objects there).
[~, gfortran_a] = system(sprintf('"%s" -print-file-name=libgfortran.a', fc));
rtdir = fileparts(strtrim(gfortran_a));
if ispc
    runtime = {fullfile(rtdir, 'libgfortran.a'), fullfile(rtdir, 'libquadmath.a')};
else
    runtime = {['-L' rtdir], '-lgfortran'};
end

fprintf('Building pepper_mex...\n');
mex('-R2018a', '-DPEPPER_GFORTRAN', ['-I' fullfile(root, 'include')], ...
    '-outdir', here, fullfile(here, 'src', 'pepper_mex.c'), lib, runtime{:});
fprintf('Done. Add %s (and %s for the cspice_* functions) to the MATLAB path.\n', ...
        here, fullfile(here, 'mice'));
end

function objs = library_objects(root)
% The library's objects (src_*.o) of fpm's most recent build directory.
d = dir(fullfile(root, 'build', '*', 'pepper', 'src_pepper_instance_module.f90.o'));
if isempty(d), objs = {}; return, end
[~, k] = max([d.datenum]);
o = dir(fullfile(d(k).folder, 'src_*.o'));
objs = fullfile({o.folder}, {o.name});
end
