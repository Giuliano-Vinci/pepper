classdef TestPepper < matlab.unittest.TestCase
    %TESTPEPPER  Tests of PEPPER's MATLAB interface, with MICE as the reference.
    %
    %   results = runtests('matlab/tests')
    %
    %   The kernels (LSK, PCK, DE440s) are read from the folder in the
    %   environment variable PEPPER_TEST_KERNELS, or downloaded once from
    %   NAIF into matlab/tests/kernels. The comparisons with MICE run when
    %   MICE (cspice_*, mice) is on the path; they are skipped otherwise.

    properties (Constant)
        Files = {'naif0012.tls', 'pck00011.tpc', 'de440s.bsp'}
        Urls = {'https://naif.jpl.nasa.gov/pub/naif/generic_kernels/lsk/naif0012.tls', ...
                'https://naif.jpl.nasa.gov/pub/naif/generic_kernels/pck/pck00011.tpc', ...
                'https://naif.jpl.nasa.gov/pub/naif/generic_kernels/spk/planets/de440s.bsp'}
        Targets = {'MOON', 'SUN', 'MARS BARYCENTER', 'JUPITER BARYCENTER', 'VENUS'}
        Corrections = {'NONE', 'LT', 'LT+S', 'CN', 'CN+S', 'XLT', 'XLT+S', 'XCN+S'}
        Frames = {'J2000', 'ECLIPJ2000', 'IAU_EARTH', 'IAU_MOON'}
    end

    properties
        Kernels cell
        Spice   % pepper.Instance (not typed: the class is on the path only after setup)
        Ctx     % pepper.Context
        HaveMice logical
        Et double
    end

    methods (TestClassSetup)
        function setup(tc)
            here = fileparts(mfilename('fullpath'));
            tc.applyFixture(matlab.unittest.fixtures.PathFixture(fileparts(here)));
            dir_ = getenv('PEPPER_TEST_KERNELS');
            if isempty(dir_)
                dir_ = fullfile(here, 'kernels');
                if ~isfolder(dir_), mkdir(dir_); end
            end
            tc.Kernels = fullfile(dir_, tc.Files);
            for i = 1:numel(tc.Files)
                if ~isfile(tc.Kernels{i})
                    websave(tc.Kernels{i}, tc.Urls{i});
                end
            end
            tc.Spice = pepper.Instance();
            tc.Spice.furnsh(tc.Kernels);
            tc.Ctx = tc.Spice.newContext();
            tc.HaveMice = exist('mice', 'file') == 3;
            if tc.HaveMice
                cspice_kclear();
                cspice_furnsh(tc.Kernels);
            end
            tc.Et = tc.Ctx.str2et({'2000 JAN 1 12:00 TDB', '2026 NOV 8 12:00', ...
                                   '2049 DEC 31 23:59:59.5'});
        end
    end

    methods (TestClassTeardown)
        function teardown(tc)
            if tc.HaveMice, cspice_kclear(); end
            delete(tc.Ctx);
            delete(tc.Spice);
        end
    end

    methods (Test)
        function shapes(tc)
            et = tc.Et;
            n = numel(et);
            tc.verifySize(et, [1 3]);
            [s, lt] = tc.Ctx.spkezr('MOON', et, 'J2000', 'LT+S', 'EARTH');
            tc.verifySize(s, [6 n]); tc.verifySize(lt, [1 n]);
            [p, lt] = tc.Ctx.spkpos('MOON', et, 'J2000', 'LT+S', 'EARTH');
            tc.verifySize(p, [3 n]); tc.verifySize(lt, [1 n]);
            tc.verifySize(tc.Ctx.pxform('J2000', 'IAU_EARTH', et), [3 3 n]);
            tc.verifySize(tc.Ctx.pxform('J2000', 'IAU_EARTH', et(1)), [3 3]);
            tc.verifySize(tc.Ctx.sxform('J2000', 'IAU_EARTH', et), [6 6 n]);
            tc.verifySize(tc.Ctx.et2utc(et, 'ISOC', 3), [n 23]);
            tc.verifySize(tc.Ctx.bodvrd('EARTH', 'RADII'), [3 1]);
            tc.verifySize(tc.Ctx.str2et(['2026 NOV 8 12:00'; '2026 NOV 9 00:00']), [1 2]);
            tc.verifySize(tc.Ctx.str2et(["2026 NOV 8", "2026 NOV 9", "2026 NOV 10"]), [1 3]);
        end

        function states_match_mice(tc)
            tc.assumeTrue(tc.HaveMice, 'MICE is not on the path');
            et = tc.Et;
            for t = tc.Targets
                for c = tc.Corrections
                    for f = tc.Frames
                        tol = TestPepper.tolerance(f{1});
                        [s, lt] = tc.Ctx.spkezr(t{1}, et, f{1}, c{1}, 'EARTH');
                        [s0, lt0] = cspice_spkezr(t{1}, et, f{1}, c{1}, 'EARTH');
                        what = sprintf('%s %s %s', t{1}, c{1}, f{1});
                        TestPepper.close(tc, s(1:3,:), s0(1:3,:), tol, what);
                        TestPepper.close(tc, s(4:6,:), s0(4:6,:), tol, what);
                        tc.verifyEqual(lt, lt0, 'RelTol', 1e-12, what);
                        [p, lt] = tc.Ctx.spkpos(t{1}, et, f{1}, c{1}, 'EARTH');
                        [p0, lt0] = cspice_spkpos(t{1}, et, f{1}, c{1}, 'EARTH');
                        TestPepper.close(tc, p, p0, tol, what);
                        tc.verifyEqual(lt, lt0, 'RelTol', 1e-12, what);
                    end
                end
            end
        end

        function frames_match_mice(tc)
            tc.assumeTrue(tc.HaveMice, 'MICE is not on the path');
            for f = tc.Frames
                tol = TestPepper.tolerance(f{1});
                tc.verifyEqual(tc.Ctx.pxform('J2000', f{1}, tc.Et), ...
                               cspice_pxform('J2000', f{1}, tc.Et), 'AbsTol', tol, f{1});
                tc.verifyEqual(tc.Ctx.sxform('J2000', f{1}, tc.Et), ...
                               cspice_sxform('J2000', f{1}, tc.Et), 'AbsTol', tol, f{1});
            end
        end

        function time_matches_mice(tc)
            tc.assumeTrue(tc.HaveMice, 'MICE is not on the path');
            times = {'2026 NOV 8 12:00:00.123', '1999-365T23:59:60.5', ...
                     'JD 2451545.0 TDB', '2016 DEC 31 23:59:60'};
            tc.verifyEqual(tc.Ctx.str2et(times), cspice_str2et(times));
            for fmt = {'C', 'D', 'J', 'ISOC', 'ISOD'}
                for prec = [0 3 6]
                    tc.verifyEqual(tc.Ctx.et2utc(tc.Et, fmt{1}, prec), ...
                                   cspice_et2utc(tc.Et, fmt{1}, prec), fmt{1});
                end
            end
            for b = {'EARTH', 'MARS', 'MOON', 'SATURN'}
                tc.verifyEqual(tc.Ctx.bodvrd(b{1}, 'RADII'), cspice_bodvrd(b{1}, 'RADII', 3));
            end
        end

        function errors(tc)
            tc.verifyError(@() tc.Spice.furnsh('no_such_kernel.bsp'), 'SPICE:NOSUCHFILE');
            tc.verifyError(@() tc.Ctx.spkezr('FOO', 0, 'J2000', 'NONE', 'EARTH'), ...
                           'SPICE:IDCODENOTFOUND');
            tc.verifyError(@() tc.Ctx.pxform('J2000', 'NOFRAME', 0), 'SPICE:UNKNOWNFRAME');
            tc.verifyError(@() tc.Ctx.str2et('not a time'), 'SPICE:UNPARSEDTIME');
            % the context is usable after an error (its status was reset)
            tc.verifySize(tc.Ctx.spkezr('MOON', 0, 'J2000', 'NONE', 'EARTH'), [6 1]);
            try
                tc.Ctx.spkezr('FOO', 0, 'J2000', 'NONE', 'EARTH');
            catch e
                tc.verifyTrue(startsWith(e.message, 'SPICE(IDCODENOTFOUND): '), e.message);
            end
            tc.verifyError(@() pepper_mex('spkezr', uint64(123456), 'MOON', 0, 'J2000', ...
                                          'NONE', 'EARTH'), 'PEPPER:badHandle');
            tc.verifyError(@() pepper_mex('nope'), 'PEPPER:badArgument');
            tc.verifyError(@() tc.Ctx.spkezr('MOON', 'x', 'J2000', 'NONE', 'EARTH'), ...
                           'PEPPER:badArgument');
        end

        function instances_are_independent(tc)
            other = pepper.Instance('InMemory', true);
            c = other.newContext();
            tc.verifyError(@() c.spkezr('MOON', 0, 'J2000', 'NONE', 'EARTH'), ...
                           'SPICE:NOLOADEDFILES');
            other.furnsh(tc.Kernels);
            [s, lt] = c.spkezr('MOON', tc.Et, 'J2000', 'LT+S', 'EARTH');
            [s0, lt0] = tc.Ctx.spkezr('MOON', tc.Et, 'J2000', 'LT+S', 'EARTH');
            tc.verifyEqual(s, s0);   % in memory or from the files: the same bits
            tc.verifyEqual(lt, lt0);
            other.unload(tc.Kernels{3});
            tc.verifyError(@() c.spkezr('MOON', 0, 'J2000', 'NONE', 'EARTH'), ...
                           'SPICE:NOLOADEDFILES');
            % deleting the instance frees its contexts
            h = c.Handle;
            delete(other);
            tc.verifyError(@() pepper_mex('spkezr', h, 'MOON', 0, 'J2000', 'NONE', 'EARTH'), ...
                           'PEPPER:badHandle');
            delete(c);   % already freed: nothing to do
        end

        function mice_compatible_functions(tc)
            here = fileparts(fileparts(mfilename('fullpath')));
            tc.applyFixture(matlab.unittest.fixtures.PathFixture(fullfile(here, 'mice')));
            tc.verifySubstring(which('cspice_spkezr'), fullfile(here, 'mice'));
            cspice_kclear();
            cspice_furnsh(tc.Kernels);
            cleanup = onCleanup(@() cspice_kclear());
            et = cspice_str2et({'2026 NOV 8 12:00', '2026 NOV 9'});
            tc.verifyEqual(et, tc.Ctx.str2et({'2026 NOV 8 12:00', '2026 NOV 9'}));
            [s, lt] = cspice_spkezr('MOON', et, 'J2000', 'LT+S', 'EARTH');
            [s0, lt0] = tc.Ctx.spkezr('MOON', et, 'J2000', 'LT+S', 'EARTH');
            tc.verifyEqual(s, s0); tc.verifyEqual(lt, lt0);
            tc.verifyEqual(cspice_spkpos('SUN', et, 'J2000', 'CN+S', 'EARTH'), ...
                           tc.Ctx.spkpos('SUN', et, 'J2000', 'CN+S', 'EARTH'));
            tc.verifyEqual(cspice_pxform('J2000', 'IAU_EARTH', et), ...
                           tc.Ctx.pxform('J2000', 'IAU_EARTH', et));
            tc.verifyEqual(cspice_sxform('J2000', 'IAU_EARTH', et), ...
                           tc.Ctx.sxform('J2000', 'IAU_EARTH', et));
            tc.verifyEqual(cspice_et2utc(et, 'C', 3), tc.Ctx.et2utc(et, 'C', 3));
            tc.verifyEqual(cspice_bodvrd('EARTH', 'RADII', 3), tc.Ctx.bodvrd('EARTH', 'RADII'));
            tc.verifyError(@() cspice_bodvrd('EARTH', 'RADII', 2), 'SPICE:ARRAYTOOSMALL');
            cspice_unload(tc.Kernels{3});
            tc.verifyError(@() cspice_spkezr('MOON', 0, 'J2000', 'NONE', 'EARTH'), ...
                           'SPICE:NOLOADEDFILES');
        end

        function generated_match_mice(tc)
            % Generated routines of each kind of argument, against MICE:
            % values, MATLAB classes and sizes.
            tc.assumeTrue(tc.HaveMice, 'MICE is not on the path');
            et = tc.Et;
            spk = tc.Kernels{3};
            cspice_kclear();
            cspice_furnsh(tc.Kernels);
            moon = cspice_spkezr('MOON', et(1), 'J2000', 'NONE', 'EARTH');
            lonlat = [0 0.5 -2; 0.1 -0.3 1.2];
            surf = cspice_latsrf('ELLIPSOID', 'EARTH', et(1), 'IAU_EARTH', lonlat);
            tle = ['1 18123U 87 53  A 87324.61041692 -.00000023  00000-0 -75103-5 0 00675'
                   '2 18123  98.8296 152.0074 0014950 168.7820 191.3688 14.12912554 21686'];
            cases = {
                % context routines: {name, args}
                'bodn2c',  {{'EARTH', 'MOON', 'NO SUCH BODY'}}   % vectorized strings, found
                'bodn2c',  {'EARTH'}
                'bodc2n',  {int32([399 301 -999999])}            % vectorized ints, strings out
                'timout',  {et, 'YYYY-MON-DD HR:MN:SC.### ::TDB'}
                'subpnt',  {'NEAR POINT/ELLIPSOID', 'EARTH', et, 'IAU_EARTH', 'LT+S', 'MOON'}
                'recgeo',  {[6378; 100; 2000], 6378.1366, 1/298.257}
                'georec',  {0.3, -0.2, 1000, 6378.1366, 1/298.257}
                'spkobj',  {spk, 1000, []}                        % cells: coverage
                'spkcov',  {spk, 301, 1000, []}
                'wnunid',  {[1; 3; 5; 8], [2; 4; 10; 12]}         % windows
                'wnintd',  {[1; 3; 5; 8], [2; 6]}
                'ktotal',  {'ALL'}
                'kdata',   {1, 'ALL'}                             % strings out, found
                'kdata',   {99, 'ALL'}
                'getelm',  {1950, tle}                            % a fixed number of strings
                'latsrf',  {'ELLIPSOID', 'EARTH', et(1), 'IAU_EARTH', lonlat}   % 3 x n out
                'srfnrm',  {'ELLIPSOID', 'EARTH', et(1), 'IAU_EARTH', surf}
                'oscltx',  {moon, et(1), 398600.435436}
                % math routines
                'axisar',  {[0; 0; 1], 0.3}
                'm2q',     {[0 -1 0; 1 0 0; 0 0 1]}
                'vhat',    {[1 2 3; 4 5 6]'}                      % vectorized vectors
                'rotate',  {0.3, 3}
                'lgrint',  {3, [1; 2; 3], [1; 4; 9], 2.5}         % workspaces
                'lgrind',  {3, [1; 2; 3], [1; 4; 9], 2.5}
                'hrmint',  {2, [0; 1], [0; 1; 1; 1], 0.5}         % yvals: 2*n
                'chbder',  {[1; 0.5; 0.25], 2, [0; 1], 0.3, 2}
                'polyds',  {[1; 2; 3], 2, 2, 0.5}
                };
            for k = 1:size(cases, 1)
                name = cases{k, 1};
                args = cases{k, 2};
                nout = nargout(['cspice_' name]);
                mice = cell(1, nout);
                [mice{:}] = feval(['cspice_' name], args{:});
                ours = cell(1, nout);
                if ismethod(tc.Ctx, name)
                    [ours{:}] = tc.Ctx.(name)(args{:});
                else
                    [ours{:}] = pepper_mex(name, args{:});
                end
                for j = 1:nout
                    what = sprintf('%s (result %d)', name, j);
                    if strcmp(name, 'ktotal')
                        % MICE documents an int32 and returns a double
                        mice{j} = int32(mice{j});
                    end
                    tc.verifyClass(ours{j}, class(mice{j}), what);
                    tc.verifySize(ours{j}, size(mice{j}), what);
                    if isfloat(mice{j}) && ~isempty(mice{j})
                        tc.verifyEqual(ours{j}, mice{j}, 'AbsTol', 1e-9 * max(1, max(abs(mice{j}(:)))), what);
                    elseif ischar(mice{j})
                        % MICE pads its rows with blanks to the longest
                        tc.verifyEqual(strtrim(cellstr(ours{j})), strtrim(cellstr(mice{j})), what);
                    else
                        tc.verifyEqual(ours{j}, mice{j}, what);
                    end
                end
            end
        end

        function generated_kinds(tc)
            % Kinds of argument MICE has no function for: strings and arrays
            % changed in place, logical arrays, strings out (the comment area
            % of a DAF, against MICE when it is on the path).
            tc.verifyEqual(pepper_mex('prefix', 'pre', 1, 'string'), 'pre string');
            tc.verifyEqual(pepper_mex('ucase_inplace', 'Moon'), 'MOON');
            tc.verifyTrue(pepper_mex('alltru', [true true]));
            tc.verifyFalse(pepper_mex('alltru', [true false]));
            tc.verifyEqual(pepper_mex('shelld', [3 1 2]), [1 2 3]);
            tc.verifyEqual(pepper_mex('shelli', int32([3; 1; 2])), int32([1; 2; 3]));
            h = tc.Ctx.dafopr(tc.Kernels{3});
            [n, buffer, done] = tc.Ctx.dafec(h, 5);
            tc.Ctx.dafcls(h);
            tc.verifyEqual(n, int32(5));
            tc.verifyFalse(done);
            if tc.HaveMice
                hm = cspice_dafopr(tc.Kernels{3});
                [bm, dm] = cspice_dafec(hm, 5, 1000);
                cspice_dafcls(hm);
                tc.verifyEqual(strtrim(cellstr(buffer)), strtrim(cellstr(bm)));
                tc.verifyEqual(done, dm);
            end
        end

        function generated_errors(tc)
            tc.verifyError(@() tc.Ctx.bodn2c(5), 'PEPPER:badArgument');
            tc.verifyError(@() tc.Ctx.bodc2n(1.5), 'PEPPER:badArgument');
            tc.verifyError(@() tc.Ctx.spkezr('MOON', [1 2 3], 'J2000', 'NONE', {'EARTH', 'SUN'}), ...
                           'PEPPER:badArgument');
            tc.verifyError(@() pepper_mex('vhat', [1 2]), 'PEPPER:badArgument');
            tc.verifyError(@() pepper_mex('vhat', [1 2 3], 4), 'PEPPER:badArgument');
            tc.verifyError(@() tc.Ctx.wnvald(2, 2, [3; 1]), 'SPICE:BADENDPOINTS');
        end
    end

    methods (Static)
        function tol = tolerance(frame)
            % Inertial frames agree to round-off. Body-fixed (IAU_*) frames
            % agree to the round-off of their rotation angle, which grows with
            % time (Earth's: 6e4 rad in 2026, whose ulp is 7e-12 rad), so
            % PEPPER and CSPICE differ by up to about 1e-11 at decades from J2000.
            tol = 1e-12;
            if startsWith(frame, 'IAU_'), tol = 1e-10; end
        end

        function close(tc, a, b, rel, what)
            % columns of a equal those of b within rel times each column's norm
            tc.verifySize(a, size(b), what);
            err = max(abs(a - b), [], 1) ./ max(vecnorm(b, 2, 1), realmin);
            tc.verifyLessThanOrEqual(max(err), rel, what);
        end
    end
end
