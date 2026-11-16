/*
 * pepper_mex.c: the MEX gateway of PEPPER's MATLAB interface.
 *
 * One MEX function, dispatched on its first argument (a command name), over
 * PEPPER's C interface (include/pepper.h). Written by hand: the handles, the
 * argument and result conversions, and these commands:
 *
 *   h = pepper_mex('new_instance', in_memory)    in_memory: -1, 0 or 1
 *       pepper_mex('free_instance', h)
 *   c = pepper_mex('new_context', h)
 *       pepper_mex('free_context', c)
 *       pepper_mex('furnsh', h, files, in_memory) files: char, char matrix, cellstr
 *
 * Generated (pepper_mex_routines.c, by tools/gen_matlab.py): a command for
 * each routine of the C interface,
 *
 *   [out1, out2, ...] = pepper_mex('name', c, in1, in2, ...)   context routines
 *   [out1, out2, ...] = pepper_mex('name', h, in1, in2, ...)   instance routines
 *   [out1, out2, ...] = pepper_mex('name', in1, in2, ...)      math routines
 *
 * with MICE's arguments and results where MICE has the routine.
 *
 * Handles are positive integer ids (uint64) of objects this MEX file owns,
 * never pointers, so a stale or made-up handle is an error, not a crash. The
 * handle 0 is the default instance and its context (created on first use),
 * which the MICE-compatible functions (cspice_*) use.
 *
 * Errors signaled by PEPPER become MATLAB errors: identifier SPICE:<NAME>,
 * message "SPICE(<NAME>): <long message>", as MICE reports them. The
 * context's (or instance's) error status is reset first.
 */
#include "mex.h"
#include <string.h>
#include <math.h>
#include <limits.h>
#include "pepper.h"

/* ---- handle registry ---- */

enum { KIND_INSTANCE = 1, KIND_CONTEXT = 2 };

typedef struct {
    uint64_t id;     /* 0: free slot */
    int kind;
    void *ptr;
    uint64_t parent; /* a context's instance */
} entry_t;

static entry_t *table = NULL;
static size_t table_n = 0;
static uint64_t next_id = 1;
static void *default_spice = NULL;
static void *default_ctx = NULL;
static int runtime_ready = 0;

static entry_t *find(uint64_t id, int kind) {
    for (size_t i = 0; i < table_n; i++)
        if (table[i].id == id && table[i].kind == kind) return &table[i];
    return NULL;
}

static uint64_t add(int kind, void *ptr, uint64_t parent) {
    size_t i;
    for (i = 0; i < table_n && table[i].id != 0; i++) {}
    if (i == table_n) {
        size_t n = table_n ? 2 * table_n : 16;
        entry_t *t = (entry_t *)mxRealloc(table, n * sizeof(entry_t));
        mexMakeMemoryPersistent(t);
        memset(t + table_n, 0, (n - table_n) * sizeof(entry_t));
        table = t;
        table_n = n;
    }
    table[i].id = next_id++;
    table[i].kind = kind;
    table[i].ptr = ptr;
    table[i].parent = parent;
    return table[i].id;
}

static void free_entry(entry_t *e) {
    if (e->kind == KIND_INSTANCE) {
        /* its contexts first: they point into it */
        for (size_t i = 0; i < table_n; i++)
            if (table[i].id && table[i].kind == KIND_CONTEXT && table[i].parent == e->id) {
                pepper_context_free(table[i].ptr);
                table[i].id = 0;
            }
        pepper_spice_free(e->ptr);
    } else {
        pepper_context_free(e->ptr);
    }
    e->id = 0;
}

static void at_exit(void) {
    for (size_t i = 0; i < table_n; i++)
        if (table[i].id && table[i].kind == KIND_CONTEXT) free_entry(&table[i]);
    for (size_t i = 0; i < table_n; i++)
        if (table[i].id) free_entry(&table[i]);
    if (default_ctx) pepper_context_free(default_ctx);
    if (default_spice) pepper_spice_free(default_spice);
    default_ctx = default_spice = NULL;
    mxFree(table);
    table = NULL;
    table_n = 0;
}

static void ensure_default(void) {
    if (!default_spice) {
        default_spice = pepper_spice_new();
        default_ctx = pepper_context_new(default_spice);
    }
}

static uint64_t handle_arg(const mxArray *a) {
    if (!mxIsNumeric(a) || mxIsComplex(a) || mxGetNumberOfElements(a) != 1)
        mexErrMsgIdAndTxt("PEPPER:badHandle", "A handle must be a numeric scalar.");
    return (uint64_t)mxGetScalar(a);
}

static void *instance_arg(const mxArray *a) {
    uint64_t id = handle_arg(a);
    if (id == 0) { ensure_default(); return default_spice; }
    entry_t *e = find(id, KIND_INSTANCE);
    if (!e) mexErrMsgIdAndTxt("PEPPER:badHandle", "Invalid or freed PEPPER instance.");
    return e->ptr;
}

static void *context_arg(const mxArray *a) {
    uint64_t id = handle_arg(a);
    if (id == 0) { ensure_default(); return default_ctx; }
    entry_t *e = find(id, KIND_CONTEXT);
    if (!e) mexErrMsgIdAndTxt("PEPPER:badHandle", "Invalid or freed PEPPER context.");
    return e->ptr;
}

/* ---- errors ---- */

static void raise(char *shortmsg, char *longmsg) {
    /* SHORT is "SPICE(NAME)": the identifier is SPICE:NAME */
    char id[64] = "SPICE:ERROR";
    char *p = strchr(shortmsg, '('), *q = strrchr(shortmsg, ')');
    if (p && q && q > p + 1 && (size_t)(q - p) < sizeof(id) - 6) {
        memcpy(id + 6, p + 1, (size_t)(q - p - 1));
        id[6 + (q - p - 1)] = '\0';
    }
    mexErrMsgIdAndTxt(id, "%s: %s", shortmsg, longmsg);
}

static void ok_ctx(void *ctx, int status) {
    if (!status) return;
    char s[64], l[2048];
    pepper_getmsg(ctx, "SHORT", sizeof s, s);
    pepper_getmsg(ctx, "LONG", sizeof l, l);
    pepper_reset(ctx);
    raise(s, l);
}

static void ok_spice(void *spice, int status) {
    if (!status) return;
    char s[64], l[2048];
    pepper_spice_getmsg(spice, "SHORT", sizeof s, s);
    pepper_spice_getmsg(spice, "LONG", sizeof l, l);
    pepper_spice_reset(spice);
    raise(s, l);
}

static void bad(const char *what, const char *expected) {
    mexErrMsgIdAndTxt("PEPPER:badArgument", "%s must be %s.", what, expected);
}

/* ---- arguments (all memory from mxMalloc: freed by MATLAB, also on errors) ---- */

static void need(int nrhs, int want, const char *name) {
    if (nrhs != want)
        mexErrMsgIdAndTxt("PEPPER:badArgument", "%s: %d arguments expected, %d given.",
                          name, want, nrhs);
}

static int is_num(const mxArray *a) {
    return (mxIsNumeric(a) || mxIsLogical(a)) && !mxIsComplex(a) && !mxIsSparse(a);
}

/* any real numeric array as doubles */
static double *to_dbl(const mxArray *a, const char *what) {
    if (!is_num(a)) bad(what, "a real numeric array");
    size_t n = mxGetNumberOfElements(a);
    if (mxIsDouble(a)) return mxGetDoubles(a);
    double *d = (double *)mxMalloc((n ? n : 1) * sizeof(double));
    const void *p = mxGetData(a);
    for (size_t i = 0; i < n; i++) {
        switch (mxGetClassID(a)) {
        case mxSINGLE_CLASS: d[i] = ((const float *)p)[i]; break;
        case mxINT8_CLASS: d[i] = ((const int8_T *)p)[i]; break;
        case mxUINT8_CLASS: d[i] = ((const uint8_T *)p)[i]; break;
        case mxINT16_CLASS: d[i] = ((const int16_T *)p)[i]; break;
        case mxUINT16_CLASS: d[i] = ((const uint16_T *)p)[i]; break;
        case mxINT32_CLASS: d[i] = ((const int32_T *)p)[i]; break;
        case mxUINT32_CLASS: d[i] = ((const uint32_T *)p)[i]; break;
        case mxINT64_CLASS: d[i] = (double)((const int64_T *)p)[i]; break;
        case mxUINT64_CLASS: d[i] = (double)((const uint64_T *)p)[i]; break;
        case mxLOGICAL_CLASS: d[i] = ((const mxLogical *)p)[i]; break;
        default: bad(what, "a real numeric array");
        }
    }
    return d;
}

/* any real numeric array of integer values as ints */
static int *to_int(const mxArray *a, const char *what) {
    size_t n = mxGetNumberOfElements(a);
    if (mxIsInt32(a)) return (int *)mxGetInt32s(a);
    const double *d = to_dbl(a, what);
    int *v = (int *)mxMalloc((n ? n : 1) * sizeof(int));
    for (size_t i = 0; i < n; i++) {
        if (d[i] != floor(d[i]) || d[i] < INT_MIN || d[i] > INT_MAX) bad(what, "integer-valued");
        v[i] = (int)d[i];
    }
    return v;
}

static double in_dbl(const mxArray *a, const char *what) {
    if (!is_num(a) || mxGetNumberOfElements(a) != 1) bad(what, "a real numeric scalar");
    return to_dbl(a, what)[0];
}

static int in_int(const mxArray *a, const char *what) {
    if (!is_num(a) || mxGetNumberOfElements(a) != 1) bad(what, "an integer scalar");
    return to_int(a, what)[0];
}

static int in_bool(const mxArray *a, const char *what) {
    if (!is_num(a) || mxGetNumberOfElements(a) != 1) bad(what, "a logical scalar");
    return to_dbl(a, what)[0] != 0;
}

/* a char row vector, or a 1x1 cell holding one */
static char *in_str(const mxArray *a, const char *what) {
    if (mxIsCell(a) && mxGetNumberOfElements(a) == 1) a = mxGetCell(a, 0);
    if (!a || !mxIsChar(a) || mxGetM(a) > 1) bad(what, "a character vector");
    return mxArrayToUTF8String(a);
}

/* strings from a char row, char matrix (one per row, trailing blanks
   removed) or cell array of char vectors */
static char **in_strs(const mxArray *a, const char *what, size_t *n) {
    char **s;
    if (mxIsCell(a)) {
        *n = mxGetNumberOfElements(a);
        s = (char **)mxMalloc((*n ? *n : 1) * sizeof(char *));
        for (size_t i = 0; i < *n; i++) {
            const mxArray *c = mxGetCell(a, i);
            if (!c || !mxIsChar(c) || mxGetM(c) > 1) bad(what, "a cell array of character vectors");
            s[i] = mxArrayToUTF8String(c);
        }
    } else if (mxIsChar(a)) {
        size_t m = mxGetM(a), w = mxGetN(a);
        const mxChar *d = mxGetChars(a);
        *n = (mxGetNumberOfElements(a) == 0) ? 0 : m;
        s = (char **)mxMalloc((*n ? *n : 1) * sizeof(char *));
        for (size_t i = 0; i < *n; i++) {
            s[i] = (char *)mxMalloc(w + 1);
            for (size_t j = 0; j < w; j++) s[i][j] = (char)d[i + j * m];
            size_t len = w;
            while (len > 0 && s[i][len - 1] == ' ') len--;
            s[i][len] = '\0';
        }
    } else {
        bad(what, "a character array or a cell array of character vectors");
        return NULL;
    }
    return s;
}

/* n strings as one block of n NUL-padded strings of the same width */
static const char *in_strblock(const mxArray *a, const char *what, int *n, int *width) {
    size_t ns, w = 1;
    char **s = in_strs(a, what, &ns);
    for (size_t i = 0; i < ns; i++)
        if (strlen(s[i]) + 1 > w) w = strlen(s[i]) + 1;
    char *b = (char *)mxCalloc((ns ? ns : 1) * w, 1);
    for (size_t i = 0; i < ns; i++) memcpy(b + i * w, s[i], strlen(s[i]));
    *n = (int)ns;
    *width = (int)w;
    return b;
}

/* a numeric array of `want` elements (0: any number, a multiple of `mult`) */
static void check_count(const mxArray *a, const char *what, size_t want, size_t mult, size_t *n) {
    if (!is_num(a)) bad(what, "a real numeric array");
    size_t k = mxGetNumberOfElements(a);
    if (want && k != want)
        mexErrMsgIdAndTxt("PEPPER:badArgument", "%s must have %zu elements (%zu given).", what, want, k);
    if (mult > 1 && k % mult)
        mexErrMsgIdAndTxt("PEPPER:badArgument", "%s must have a multiple of %zu elements.", what, mult);
    if (n) *n = k;
}

static const double *in_dbls(const mxArray *a, const char *what, size_t want, size_t mult, size_t *n) {
    check_count(a, what, want, mult, n);
    return to_dbl(a, what);
}

static const int *in_ints(const mxArray *a, const char *what, size_t want, size_t mult, size_t *n) {
    check_count(a, what, want, mult, n);
    return to_int(a, what);
}

/* an array the routine changes: a copy, of the routine's shape, returned */
static mxArray *inout_arr(const mxArray *a, const char *what, int is_int, size_t rows, size_t cols) {
    check_count(a, what, rows * cols, 1, NULL);
    if (is_int) {
        mxArray *m = mxCreateNumericMatrix(rows, cols, mxINT32_CLASS, mxREAL);
        memcpy(mxGetInt32s(m), to_int(a, what), rows * cols * sizeof(int));
        return m;
    }
    mxArray *m = mxCreateDoubleMatrix(rows, cols, mxREAL);
    memcpy(mxGetDoubles(m), to_dbl(a, what), rows * cols * sizeof(double));
    return m;
}

/* Vectorized arguments: `count` values of `per` elements each. The call is
   made n times; an argument with one value is used for all. */
static size_t vec_count(const mxArray *a, const char *what, size_t per, size_t *n, size_t *stride) {
    size_t k = mxIsChar(a) || mxIsCell(a) ? 0 : mxGetNumberOfElements(a);
    if (k == 0 || k % per)
        mexErrMsgIdAndTxt("PEPPER:badArgument", "%s must have a multiple of %zu elements, at least %zu.",
                          what, per, per);
    size_t count = k / per;
    if (count > 1) {
        if (*n > 1 && *n != count)
            mexErrMsgIdAndTxt("PEPPER:badArgument", "%s: %zu values given, %zu expected (the other "
                              "vectorized arguments).", what, count, *n);
        *n = count;
    }
    *stride = count > 1 ? per : 0;
    return count;
}

static const double *vec_dbls(const mxArray *a, const char *what, size_t per, size_t *n, size_t *stride) {
    if (!is_num(a)) bad(what, "a real numeric array");
    vec_count(a, what, per, n, stride);
    return to_dbl(a, what);
}

static const int *vec_ints(const mxArray *a, const char *what, size_t per, size_t *n, size_t *stride) {
    if (!is_num(a)) bad(what, "a real numeric array");
    vec_count(a, what, per, n, stride);
    return to_int(a, what);
}

static char **vec_strs(const mxArray *a, const char *what, size_t *n, size_t *stride) {
    size_t count;
    char **s = in_strs(a, what, &count);
    if (count == 0) bad(what, "a string or a list of strings");
    if (count > 1) {
        if (*n > 1 && *n != count)
            mexErrMsgIdAndTxt("PEPPER:badArgument", "%s: %zu strings given, %zu expected (the other "
                              "vectorized arguments).", what, count, *n);
        *n = count;
    }
    *stride = count > 1 ? 1 : 0;
    return s;
}

/* ---- SPICE cells (SPICELIB's layout: 6 control elements, the size in the
   fifth, the cardinality in the sixth, then the elements) ---- */

#define CELL_MIN 2000   /* the size of a cell a routine fills (SpiceyPy's default) */

static void *new_cell(int is_int, size_t size) {
    if (is_int) {
        int *c = (int *)mxCalloc(6 + size, sizeof(int));
        c[4] = (int)size;
        return c;
    }
    double *c = (double *)mxCalloc(6 + size, sizeof(double));
    c[4] = (double)size;
    return c;
}

static size_t cell_size(const void *c, int is_int) {
    return is_int ? (size_t)((const int *)c)[4] : (size_t)((const double *)c)[4];
}

/* a cell from its elements (a vector), with room for `extra` more */
static void *in_cell(const mxArray *a, const char *what, int is_int, size_t extra) {
    size_t n;
    check_count(a, what, 0, 1, &n);
    void *c = new_cell(is_int, n + extra);
    if (is_int) {
        memcpy((int *)c + 6, to_int(a, what), n * sizeof(int));
        ((int *)c)[5] = (int)n;
    } else {
        memcpy((double *)c + 6, to_dbl(a, what), n * sizeof(double));
        ((double *)c)[5] = (double)n;
    }
    return c;
}

/* a cell's elements as a column */
static mxArray *out_cell(const void *c, int is_int) {
    if (is_int) {
        size_t n = (size_t)((const int *)c)[5];
        mxArray *m = mxCreateNumericMatrix(n, 1, mxINT32_CLASS, mxREAL);
        memcpy(mxGetInt32s(m), (const int *)c + 6, n * sizeof(int));
        return m;
    }
    size_t n = (size_t)((const double *)c)[5];
    mxArray *m = mxCreateDoubleMatrix(n, 1, mxREAL);
    memcpy(mxGetDoubles(m), (const double *)c + 6, n * sizeof(double));
    return m;
}

/* ---- results ---- */

/* '' (0x0), as MICE returns an empty string */
static mxArray *empty_char(void) {
    mwSize d[2] = {0, 0};
    return mxCreateCharArray(2, d);
}

/* n strings at block + i * stride, as the rows of a char matrix */
static mxArray *out_rows(const char *block, size_t n, size_t stride) {
    if (n == 0 || (n == 1 && !block[0])) return empty_char();
    const char **rows = (const char **)mxMalloc(n * sizeof(char *));
    for (size_t i = 0; i < n; i++) rows[i] = block + i * stride;
    return mxCreateCharMatrixFromStrings((mwSize)n, rows);
}

/* n NUL-terminated strings one after the other */
static mxArray *out_strlist(const char *block, int n) {
    if (n <= 0 || !block) return empty_char();
    const char **rows = (const char **)mxMalloc((size_t)n * sizeof(char *));
    for (int i = 0; i < n; i++) {
        rows[i] = block;
        block += strlen(block) + 1;
    }
    return mxCreateCharMatrixFromStrings((mwSize)n, rows);
}

static mxArray *out_strn(const char *s, int len) {
    if (!s || len <= 0) return empty_char();
    char *b = (char *)mxCalloc((size_t)(len > 0 ? len : 0) + 1, 1);
    if (s && len > 0) memcpy(b, s, (size_t)len);
    return mxCreateString(b);
}

static mxArray *out_bools(const int *v, size_t rows, size_t cols) {
    mxArray *m = mxCreateLogicalMatrix(rows, cols);
    mxLogical *l = mxGetLogicals(m);
    for (size_t i = 0; i < rows * cols; i++) l[i] = v[i] != 0;
    return m;
}

static mxArray *out_int(int v) {
    mxArray *m = mxCreateNumericMatrix(1, 1, mxINT32_CLASS, mxREAL);
    *mxGetInt32s(m) = v;
    return m;
}

/* a result kept by the context (rows x cols elements) */
static mxArray *out_copy(const void *p, int is_int, int rows, int cols) {
    size_t r = rows > 0 ? (size_t)rows : 0, c = cols > 0 ? (size_t)cols : 0;
    mxArray *m = is_int ? mxCreateNumericMatrix(r, c, mxINT32_CLASS, mxREAL)
                        : mxCreateDoubleMatrix(r, c, mxREAL);
    if (p && r && c) memcpy(mxGetData(m), p, r * c * (is_int ? sizeof(int) : sizeof(double)));
    return m;
}

static mxArray *new_array(int is_int, size_t ndim, const size_t *dims) {
    mwSize d[4];
    for (size_t i = 0; i < ndim; i++) d[i] = dims[i];
    return mxCreateNumericArray(ndim, d, is_int ? mxINT32_CLASS : mxDOUBLE_CLASS, mxREAL);
}

static void set_out(int nlhs, mxArray *plhs[], int k, mxArray *m) {
    if (k < (nlhs > 0 ? nlhs : 1)) plhs[k] = m;
}

/* ---- the generated commands ---- */

enum { OWN_CTX, OWN_SPICE, OWN_PURE };

typedef void (*routine_fn)(void *h, int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[]);

typedef struct {
    const char *name;
    int owner;
    routine_fn fn;
} routine_t;

#include "pepper_mex_routines.c"

static int by_name(const void *key, const void *r) {
    return strcmp((const char *)key, ((const routine_t *)r)->name);
}

/* ---- the gateway ---- */

void mexFunction(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[]) {
    if (!runtime_ready) {
        pepper_runtime_init();
        mexAtExit(at_exit);
        runtime_ready = 1;
    }
    if (nrhs < 1 || !mxIsChar(prhs[0]))
        mexErrMsgIdAndTxt("PEPPER:badArgument", "The first argument must be a command name.");
    char cmd[64];
    mxGetString(prhs[0], cmd, sizeof cmd);

    if (!strcmp(cmd, "new_instance")) {
        need(nrhs - 1, 1, cmd);
        void *spice = pepper_spice_new();
        pepper_spice_set_in_memory(spice, in_int(prhs[1], "in_memory"));
        plhs[0] = mxCreateNumericMatrix(1, 1, mxUINT64_CLASS, mxREAL);
        *(uint64_t *)mxGetData(plhs[0]) = add(KIND_INSTANCE, spice, 0);
    } else if (!strcmp(cmd, "new_context")) {
        need(nrhs - 1, 1, cmd);
        uint64_t id = handle_arg(prhs[1]);
        entry_t *e = find(id, KIND_INSTANCE);
        if (!e) mexErrMsgIdAndTxt("PEPPER:badHandle", "Invalid or freed PEPPER instance.");
        plhs[0] = mxCreateNumericMatrix(1, 1, mxUINT64_CLASS, mxREAL);
        *(uint64_t *)mxGetData(plhs[0]) = add(KIND_CONTEXT, pepper_context_new(e->ptr), id);
    } else if (!strcmp(cmd, "free_instance") || !strcmp(cmd, "free_context")) {
        /* freeing an unknown or already freed handle does nothing (objects
           deleted after a `clear mex`) */
        need(nrhs - 1, 1, cmd);
        entry_t *e = find(handle_arg(prhs[1]), cmd[5] == 'i' ? KIND_INSTANCE : KIND_CONTEXT);
        if (e) free_entry(e);
    } else if (!strcmp(cmd, "furnsh")) {
        need(nrhs - 1, 3, cmd);
        void *spice = instance_arg(prhs[1]);
        int in_memory = in_int(prhs[3], "in_memory");
        size_t n;
        char **f = in_strs(prhs[2], "file", &n);
        for (size_t i = 0; i < n; i++) ok_spice(spice, pepper_spice_furnsh(spice, f[i], in_memory));
    } else {
        const routine_t *r = (const routine_t *)bsearch(cmd, routines, sizeof routines / sizeof *routines,
                                                        sizeof *routines, by_name);
        if (!r) mexErrMsgIdAndTxt("PEPPER:badArgument", "Unknown command '%s'.", cmd);
        if (r->owner == OWN_PURE) {
            r->fn(NULL, nlhs, plhs, nrhs - 1, prhs + 1);
        } else {
            if (nrhs < 2) mexErrMsgIdAndTxt("PEPPER:badArgument", "%s: a handle expected.", cmd);
            void *h = r->owner == OWN_CTX ? context_arg(prhs[1]) : instance_arg(prhs[1]);
            r->fn(h, nlhs, plhs, nrhs - 2, prhs + 2);
        }
    }
}
