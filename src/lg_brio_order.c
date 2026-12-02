/*
 * lg_brio_order.c -- insertion order for connect (2D)
 *
 * connect inserts the points one at a time; each insertion starts its
 * search for the triangle containing the new point from the triangle
 * made last. When consecutive points are far apart, each search walks
 * across the mesh and the time grows close to N**2.
 *
 * lg_brio_order puts a list of points in a Biased Randomized Insertion
 * Order (N. Amenta, S. Choi, G. Rote, "Incremental constructions con
 * BRIO", Symposium on Computational Geometry 2003): the points are
 * split at random into rounds that double in size (about half the
 * points in the last round, a quarter in the one before, ...), each
 * round is sorted along a Morton (Z-order) curve, and the rounds are
 * inserted smallest first. Within a round consecutive points are close
 * (short searches); the random rounds keep the expected-case bounds of
 * random insertion. The random choices come from a fixed seed, so a run
 * is reproducible.
 *
 * lg_brio_order (2D connect): the Morton key uses the two coordinates
 * with the largest spread of the listed points (any plane: xy, xz, yz
 * or tilted). lg_brio_order3 (3D connect): all three coordinates.
 *
 * lg_connect_order_set(iold) records the connect option old_order
 * (1: keep the order of LaGriT V3.3.3 and earlier, 0: BRIO, the
 * default); lg_connect_order_get(iold) returns it.
 * lg_connect_opts_set(noadd,check) and lg_connect_opts_get record the
 * options noadd and check_interface (1 given, 0 not), read from any
 * position of the command by connect_order_opt.f.
 * lg_connect_exact_set(iexact) / lg_connect_exact_get: the option exact
 * (3D: exact in-sphere tests; 1 given, 0 not).
 *
 * Called from Fortran (8-byte integers):
 *   call lg_brio_order(n,list,xic,yic,zic)       (2D)
 *   call lg_brio_order3(n,list,xic,yic,zic)      (3D)
 *   n        number of entries in list
 *   list(n)  point numbers (1-based); reordered in place
 *
 * Written for LaGriT, Nov 2026.
 */

#include <stdint.h>
#include <stdlib.h>

static int64_t old_order = 0;
static int64_t opt_noadd = 0, opt_check = 0;

void lg_connect_opts_set_(const int64_t *noadd, const int64_t *check)
{
    opt_noadd = *noadd ? 1 : 0;
    opt_check = *check ? 1 : 0;
}

static int64_t opt_exact = 0, opt_nohull = 0;

/* connect / nohull: 3D, do not fill to the convex hull */
void lg_connect_nohull_set_(const int64_t *v) { opt_nohull = *v ? 1 : 0; }
void lg_connect_nohull_get_(int64_t *v) { *v = opt_nohull; }

/* connect / exact: 3D in-sphere tests exact (lg_predicates3d.c) */
void lg_connect_exact_set_(const int64_t *iexact)
{
    opt_exact = *iexact ? 1 : 0;
}

void lg_connect_exact_get_(int64_t *iexact)
{
    *iexact = opt_exact;
}

/* connect / exact / desliver [, tol] (lg_connect_desliver_set):
   *given 1 when the keyword was in the command, *tol its value (or a
   negative number when none was given). lg_connect_desliver_get
   returns the tolerance to use: tol as given; 1e-10 (cv_dual's
   delaunay_tol) when not given, the default with exact; 0 is off. */
static int64_t opt_desliver_given = 0;
static double opt_desliver_tol = -1.0;

void lg_connect_desliver_set_(const int64_t *given, const double *tol)
{
    opt_desliver_given = *given ? 1 : 0;
    opt_desliver_tol = *tol;
}

void lg_connect_desliver_get_(int64_t *given, double *tol)
{
    *given = opt_desliver_given;
    *tol = (opt_desliver_given && opt_desliver_tol >= 0.0)
               ? opt_desliver_tol : 1.0e-10;
}

void lg_connect_opts_get_(int64_t *noadd, int64_t *check)
{
    *noadd = opt_noadd;
    *check = opt_check;
}

void lg_connect_order_set_(const int64_t *iold)
{
    old_order = *iold ? 1 : 0;
}

void lg_connect_order_get_(int64_t *iold)
{
    *iold = old_order;
}

typedef struct {
    uint64_t key;   /* round in the top bits, then the Morton key */
    int64_t pt;
} item_t;

static int cmp_item(const void *p, const void *q)
{
    const item_t *a = p, *b = q;
    if (a->key != b->key) return a->key < b->key ? -1 : 1;
    return a->pt < b->pt ? -1 : (a->pt > b->pt);
}

/* spread the low 29 bits of v to the even bit positions */
static uint64_t spread(uint64_t v)
{
    v &= 0x1fffffffULL;
    v = (v | (v << 16)) & 0x0000ffff0000ffffULL;
    v = (v | (v << 8)) & 0x00ff00ff00ff00ffULL;
    v = (v | (v << 4)) & 0x0f0f0f0f0f0f0f0fULL;
    v = (v | (v << 2)) & 0x3333333333333333ULL;
    v = (v | (v << 1)) & 0x5555555555555555ULL;
    return v;
}

/* spread the low 19 bits of v to every third bit position */
static uint64_t spread3(uint64_t v)
{
    v &= 0x7ffffULL;
    v = (v | (v << 32)) & 0x001f00000000ffffULL;
    v = (v | (v << 16)) & 0x001f0000ff0000ffULL;
    v = (v | (v << 8)) & 0x100f00f00f00f00fULL;
    v = (v | (v << 4)) & 0x10c30c30c30c30c3ULL;
    v = (v | (v << 2)) & 0x1249249249249249ULL;
    return v;
}

/* splitmix64: a small, well-mixed generator */
static uint64_t next_random(uint64_t *s)
{
    uint64_t z = (*s += 0x9e3779b97f4a7c15ULL);
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ULL;
    z = (z ^ (z >> 27)) * 0x94d049bb133111ebULL;
    return z ^ (z >> 31);
}

static void brio(int ndim, const int64_t *n, int64_t *list,
                 const double *xic, const double *yic, const double *zic)
{
    const double *C[3];
    double lo[3], hi[3], sp[3], scale[3];
    int ax[3], k, nround;
    int64_t i, m = *n;
    uint64_t seed = 0x4c614772695400ULL ^ (uint64_t) m;   /* "LaGriT" */
    item_t *it;

    if (m < 2) return;
    it = malloc(sizeof(item_t) * m);
    if (!it) return;                 /* keep the order given */

    C[0] = xic; C[1] = yic; C[2] = zic;
    for (k = 0; k < 3; k++) {
        lo[k] = hi[k] = C[k][list[0] - 1];
        for (i = 1; i < m; i++) {
            double v = C[k][list[i] - 1];
            if (v < lo[k]) lo[k] = v;
            if (v > hi[k]) hi[k] = v;
        }
        sp[k] = hi[k] - lo[k];
    }
    if (ndim == 3) {
        ax[0] = 0; ax[1] = 1; ax[2] = 2;
        for (k = 0; k < 3; k++)
            scale[k] = sp[k] > 0.0 ? 524287.0 / sp[k] : 0.0;
    } else {
        /* the two coordinates with the largest spread */
        k = (sp[0] <= sp[1] && sp[0] <= sp[2]) ? 0 :
            (sp[1] <= sp[2] ? 1 : 2);
        ax[0] = (k + 1) % 3;
        ax[1] = (k + 2) % 3;
        if (ax[0] > ax[1]) { int t = ax[0]; ax[0] = ax[1]; ax[1] = t; }
        ax[2] = k;
        for (k = 0; k < 2; k++)
            scale[k] = sp[ax[k]] > 0.0 ? 536870911.0 / sp[ax[k]] : 0.0;
    }

    /* number of rounds: the first round has about 100 points or more */
    nround = 0;
    while ((m >> (nround + 1)) >= 100 && nround < 30) nround++;

    for (i = 0; i < m; i++) {
        int64_t p = list[i] - 1;
        uint64_t u = (uint64_t) ((C[ax[0]][p] - lo[ax[0]]) * scale[0]);
        uint64_t v = (uint64_t) ((C[ax[1]][p] - lo[ax[1]]) * scale[1]);
        uint64_t mk;
        uint64_t r = next_random(&seed);
        int round = 0;
        /* round = number of trailing one bits, capped: 0 with
           probability 1/2 (the last round), 1 with 1/4, ... */
        while (round < nround && (r & 1)) { round++; r >>= 1; }
        if (ndim == 3) {
            uint64_t w = (uint64_t) ((C[2][p] - lo[2]) * scale[2]);
            mk = spread3(u) | (spread3(v) << 1) | (spread3(w) << 2);
        } else {
            mk = spread(u) | (spread(v) << 1);
        }
        /* rounds with more trailing ones go first */
        it[i].key = ((uint64_t) (nround - round) << 58) | mk;
        it[i].pt = list[i];
    }
    qsort(it, m, sizeof(item_t), cmp_item);
    for (i = 0; i < m; i++) list[i] = it[i].pt;
    free(it);
}

void lg_brio_order_(const int64_t *n, int64_t *list, const double *xic,
                    const double *yic, const double *zic)
{
    brio(2, n, list, xic, yic, zic);
}

void lg_brio_order3_(const int64_t *n, int64_t *list, const double *xic,
                     const double *yic, const double *zic)
{
    brio(3, n, list, xic, yic, zic);
}
