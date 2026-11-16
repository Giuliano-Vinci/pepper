# PEPPER for MATLAB

A MATLAB interface to PEPPER, through its C interface (`include/pepper.h`)
and one MEX file, `pepper_mex`. Two ways to use it:

- **MICE-compatible functions** (`matlab/mice/cspice_*.m`): the functions of
  NAIF's [MICE](https://naif.jpl.nasa.gov/naif/toolkit_MATLAB.html) with
  their arguments and results, on a default PEPPER instance. A MICE program
  runs with PEPPER when `matlab/mice` comes before MICE on the path.
- **Instances and contexts** (`pepper.Instance`, `pepper.Context`): PEPPER's
  own model. An instance holds kernels; any number of instances, each
  independent; kernels read whole into memory with `InMemory`.

```matlab
spice = pepper.Instance();                 % or pepper.Instance('InMemory', true)
spice.furnsh({'naif0012.tls', 'pck00011.tpc', 'de440s.bsp'});
ctx = spice.newContext();

et = ctx.str2et({'2026 NOV 8 12:00', '2026 NOV 9'});          % 1x2
[state, lt] = ctx.spkezr('MOON', et, 'J2000', 'LT+S', 'EARTH');  % 6x2, 1x2
r = ctx.pxform('J2000', 'IAU_EARTH', et);                     % 3x3x2
utc = ctx.et2utc(et, 'ISOC', 3);                              % 2x23 char
radii = ctx.bodvrd('EARTH', 'RADII');                         % 3x1
```

```matlab
addpath('matlab', 'matlab/mice')   % before MICE, if MICE is on the path too
cspice_furnsh('kernels.tm')
[state, lt] = cspice_spkezr('MOON', et, 'J2000', 'LT+S', 'EARTH');
```

Errors are MATLAB errors with identifier `SPICE:<NAME>` and the message
`SPICE(<NAME>): <long message>`, as MICE prints them:

```matlab
try
    ctx.spkezr('FOO', et, 'J2000', 'NONE', 'EARTH')
catch e
    e.identifier   % 'SPICE:IDCODENOTFOUND'
end
```

## Coverage

The routines of the C interface (947 of its 952): 701 methods of
`pepper.Context`, 16 of `pepper.Instance`, and the math routines as
`pepper_mex` commands. Left out: the GF routines that take callbacks
(`gf_event`, `gffove`, `gfocce`) and `inslad`/`inslai` (they write past
the array given). Of MICE's 395 functions, 335 are in `matlab/mice` (the
list, and why the others are not: [COVERAGE.md](COVERAGE.md)). MICE's
planes and ellipses are structures, PEPPER's arrays: the routines that take
or return them are not among the `cspice_` functions. Where MICE has a routine, the method
and the `cspice_` function take MICE's arguments and return MICE's results:

- in MICE's order and with its names, found flags returned (not errors);
- integers as `int32`, flags as `logical`, indices counted from 1;
- windows and other cells as vectors of their elements (`[2n,1]`);
- vectorized as MICE is (95 routines): an argument of size `[1,n]`, `[3,n]`,
  `[3,3,n]`, or n strings, gives results stacked along a last dimension.

The other routines take the Fortran arguments in order, the counts of the
arrays given taken from the arrays (`help pepper.ContextRoutines.<name>`).

## Building

Requires MATLAB with a C compiler for MEX and gfortran of the same
toolchain, and [fpm](https://fpm.fortran-lang.org) 0.13:

- **Windows:** the MinGW64 compiler (Add-Ons: "MATLAB Support for MinGW-w64
  C/C++/Fortran Compiler"), selected with `mex -setup C`. Its gfortran
  (14.2 in R2026a) builds the library. The Fortran runtime is linked into
  `pepper_mex.mexw64` statically: nothing else to install or ship.
- **Linux, macOS:** gfortran on the PATH; the library is compiled with
  `-fPIC`. Linux (Ubuntu, gfortran 14) is built and tested by the CI
  (`.github/workflows/matlab.yml`); macOS is not tested yet.

```matlab
cd matlab
build_pepper                       % or build_pepper('Fpm', 'C:\path\to\fpm.exe')
addpath(pwd, fullfile(pwd, 'mice'))
```

`build_pepper` builds the library with fpm (release profile) into
`build/`, archives it as `build/matlab/libpepper.a`, and compiles
`src/pepper_mex.c` against it into `matlab/pepper_mex.<mexext>`.

## Tests

```matlab
results = runtests('matlab/tests')
```

The tests compare PEPPER with MICE (when MICE is on the path) for states
over targets, aberration corrections and frames, rotations, time
conversions and body constants, and generated routines of each kind of
argument (values, MATLAB classes and sizes). They read the kernels from the folder in
`PEPPER_TEST_KERNELS`, or download NAIF's LSK, PCK and DE440s once into
`matlab/tests/kernels`.

## Generated code

`tools/gen_matlab.py` (run by `tools/gen_capi.py`, or alone:
`pixi run gen-matlab`) writes `src/pepper_mex_routines.c` (a MEX command per
routine), `+pepper/ContextRoutines.m`, `+pepper/InstanceRoutines.m`,
`mice/cspice_*.m` and `COVERAGE.md` from the routines gen_capi.py parses, and
MICE's signatures in `tools/mice_signatures.json` (extracted from the headers
of MICE N0067's `cspice_*.m`; refresh: `python tools/gen_matlab.py --mice
<mice>/src/mice`). Written by hand: `src/pepper_mex.c` (handles,
conversions, `furnsh`), `+pepper/Instance.m`, `+pepper/Context.m`,
`mice/cspice_furnsh.m` and `mice/cspice_bodvrd.m`.

## Design

- One MEX gateway (`src/pepper_mex.c`) dispatching on a command name, over
  the C interface. Handles are integer ids of objects the MEX file owns, not
  pointers: a stale handle is an error, not a crash. Deleting an instance
  frees its contexts. `clear mex` frees everything.
- The handle 0 is the default instance and its context, created on first
  use, which the `cspice_*` functions use.
- Loops over `et` run in C: one call from MATLAB per vector.
