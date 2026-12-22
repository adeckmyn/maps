#include <stdlib.h>
#include <R_ext/Rdynload.h>

/* .C calls */
extern void char_to_ascii(int *n, char **s, int *result);
extern void kernel_region_region(int *n, int *d, double *x, int *region, double *lambda, int *nr, double *krr);
extern void kernel_region_x(int *n, int *d, double *x, int *region, int *no, double *xo, double *lambda, int *nr, double *krx);
extern void kernel_smooth(int *n, int *d, double *x, double *zr, int *region, int *no, double *xo, double *zo, double *lambda, int *normalize);
extern void map_clip_poly(double* xin, double *yin, int *nin, double* xout, double *yout, int *nout, double *xlim, int *inside, int *poly, int *npoly);
extern void map_getg(char **database, int *which, int *nwhich, int *sl, int *retlines, double *range, int *fill);
extern void map_getl(char **database, int *which, int *nwhich, int *getcoords, double *x, double *y, double *range, int *fill);
extern void map_in_one_polygon(double *px, double *py, int *np, double *x, double *y, int *n, int *result, int *hit);
extern void map_in_polygon(double *px, double *py, int *np, double *x, double *y, int *n, int *result);
extern void map_match(int *ntable, char **table, int *nx, char **x, int *result, int *exact);
extern void map_thin(double *x, double *y, int *n, double *delta, int *symmetric);
extern void map_type(char **database, int *type);
extern void map_where(char **database, double *x, double *y, int *n, int *poly);
extern void map_wrap_poly(double *xin, double *yin, int *nin, double *xout, double *yout, int *nout, double *xmin, double *xmax, int *poly, int *npoly, double *antarctica);

static const R_CMethodDef CEntries[] = {
    {"char_to_ascii",        (DL_FUNC) &char_to_ascii,         3},
    {"kernel_region_region", (DL_FUNC) &kernel_region_region,  7},
    {"kernel_region_x",      (DL_FUNC) &kernel_region_x,       9},
    {"kernel_smooth",        (DL_FUNC) &kernel_smooth,        10},
    {"map_clip_poly",        (DL_FUNC) &map_clip_poly,        10},
    {"map_getg",              (DL_FUNC) &map_getg,             7},
    {"map_getl",              (DL_FUNC) &map_getl,             8},
    {"map_in_one_polygon",   (DL_FUNC) &map_in_one_polygon,    8},
    {"map_in_polygon",       (DL_FUNC) &map_in_polygon,        7},
    {"map_match",            (DL_FUNC) &map_match,             6},
    {"map_thin",              (DL_FUNC) &map_thin,             5},
    {"map_type",              (DL_FUNC) &map_type,             2},
    {"map_where",            (DL_FUNC) &map_where,             5},
    {"map_wrap_poly",        (DL_FUNC) &map_wrap_poly,        11},
    {NULL, NULL, 0}
};

void R_init_maps(DllInfo *dll)
{
    R_registerRoutines(dll, CEntries, NULL, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}

