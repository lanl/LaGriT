/* cvor_balls.c: conforming Voronoi seeds from balls sampled on a surface
   mesh with materials (a PLC, piecewise linear complex). Called by
   createpts / conforming_voronoi (createpts_cvor_lg.f90, which has the
   interfaces). Ported Dec 2026 from the prototype ballsamp.c.

   THE IDEA (VoroCrust's scheme). Cover the surfaces of the PLC with balls
   whose centers lie on them: first at the corners, then along the feature
   lines, then on the facets. Where three balls meet, their spheres cross at
   two points, one on each side of the surface. Those points are the seeds.
   The Voronoi face between the two seeds of a pair lies on the surface.
   The surface mesh is geometry only: its vertices do not set where the
   balls go, except that a corner of the PLC gets a ball, and a vertex where
   the surface is rough or comes to a point (vertex_ball). (The scheme:
   Abdelkader et al., VoroCrust: Voronoi Meshing Without Clipping, ACM
   Transactions on Graphics 39(3), 2020. The size rule and the repairs here
   are our own.)

   THE SIZE RULE. A ball at p has radius
        r = min( h(p), frac * d(p) ),    frac = 0.48
   h(p) is the size field; d(p) is the distance to the nearest facet, line
   or corner that is not part of the smooth sheet or line p itself lies on
   (see Sig). As frac is below 1/2, balls on two different sheets never
   touch. On flat facets every pair is then a mirror image across its facet,
   so the faces are exact at any angle between surfaces.

   IN 2D the PLC is lines in a plane of constant z, with a material on each
   side, and everything goes one dimension down (flat = 1, no facets): the
   lines are covered with disks, two circles that meet cross at two points,
   one on each side of the line, and those are the seeds. A seed's "third
   ball" is its first one again.

   CONTENTS (routines named cvor_... are called from Fortran, the others only
   from here)
     Memory: grab, more
     Random numbers, distance: rnd, cvor_seed, dist
     A tree of boxes: cmp_center, build, tree_make, tree_free, box_dist
     The PLC: seg_dist, tri_dist, cvor_geom, ray_up, ray_up2, cvor_material
     Distance to other sheets and lines: nearest_other
     The size field h: cvor_size, h_at
     The balls, in hash grids: cell_key, cell_size, link_ball, cvor_reset,
       add_ball, cover, grade_cap, radius_at, cvor_cap
     Sampling: cvor_corners, cvor_vertices, vertex_ball, cvor_lines, in_ball,
       sheet_normal, cvor_facets
     Holes: meeting, facets_in, pair_on_facets, cvor_holes
     For compute / plc_check: cvor_places, cvor_facet_sizes, cvor_why
     Seeds: three_balls, two_disks, cvor_triples, cvor_nball, cvor_getballs,
       cvor_seeds, points_near, cvor_thin
     Interior fill: size_search, fill_size, octree, quadtree, cvor_cand,
       cvor_getcand, cvor_poisson, cvor_free

   READING THE CODE
   - ball i is B + 4 * i: center x y z, then the radius B[4 * i + 3].
   - facet i's three vertices are the 9 numbers T + 9 * i; segment i's two
     ends are the 6 numbers Sg + 6 * i. Everything is numbered from 0.
   - "CSR" arrays hold lists of different lengths end to end: list i is
     entries off[i] .. off[i+1]-1.
   - the state (PLC, size field, balls, seeds) is in static variables: one
     model at a time, one thread. Order of calls: cvor_seed, cvor_geom,
     cvor_size, cvor_reset, cvor_corners, cvor_vertices (3D), then rounds of
     cvor_lines, cvor_facets, cvor_holes and cvor_triples, then cvor_thin,
     cvor_cand and cvor_poisson; cvor_free last.
   - an int has 4 bytes and a long 8; LaGriT's Fortran integers have 8, so the
     Fortran side converts (iso_c_binding).

   General 3D: no direction is special. */
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef double D;

/* cvor_tell (createpts_cvor_lg.f90): shows how far a long step is. done of
   all is done; n is what is made so far. It looks at the clock and prints
   seldom; still, call it only every few hundred turns of a loop. */
void cvor_tell(long done, long all, long n);

#define DOT(a, b) ((a)[0] * (b)[0] + (a)[1] * (b)[1] + (a)[2] * (b)[2])

/* ================================ Memory ================================ */

/* grab: malloc, or stop: there is no way to go on without the memory. */
static void *grab(size_t n) {
    void *p = malloc(n ? n : 1);
    if (!p) {
        printf("\nERROR createpts / conforming_voronoi: out of memory (%.0f MB"
               " more were needed)\n", n / 1e6);
        exit(1);
    }
    return p;
}

/* more: realloc, the same. */
static void *more(void *old, size_t n) {
    void *p = realloc(old, n ? n : 1);
    if (!p) {
        printf("\nERROR createpts / conforming_voronoi: out of memory (%.0f MB"
               " were needed)\n", n / 1e6);
        exit(1);
    }
    return p;
}

/* ======================= Random numbers, distance ======================= */

static uint64_t S0 = 88172645463325252ULL; /* the generator's state */

/* rnd: a random number, 0 <= x < 1 (xorshift64). The same start value gives
   the same numbers, so a run can be repeated exactly. */
static D rnd(void) {
    S0 ^= S0 << 13;
    S0 ^= S0 >> 7;
    S0 ^= S0 << 17;
    return (S0 >> 11) * (1.0 / 9007199254740992.0);
}

/* cvor_seed: start the random numbers. In: s, any whole number. */
void cvor_seed(long s) {
    S0 = 88172645463325252ULL ^ ((uint64_t)s * 0x9E3779B97F4A7C15ULL);
    if (!S0) S0 = 1; /* zero would stay zero for ever */
    for (int i = 0; i < 20; i++) rnd();
}

/* dist: the distance between points a and b. */
static D dist(const D *a, const D *b) {
    D x = a[0] - b[0], y = a[1] - b[1], z = a[2] - b[2];
    return sqrt(x * x + y * y + z * z);
}

/* =========================== A tree of boxes ============================
   Finds the nearest facet, segment or ball without looking at all of them.
   Each node has the box around its items. A node is split in two halves
   until it has 6 items or fewer. */

typedef struct {
    D lo[3], hi[3]; /* the box around everything below this node */
    D w;            /* the smallest weight below this node */
    int a, b;       /* its two children; a = -1 for a leaf */
    int s, n;       /* its items: id[s] .. id[s + n - 1] */
} Node;
typedef struct {
    Node *nd; /* the nodes; nd[0] is the root */
    int *id;  /* item numbers, in tree order */
    int nn;   /* how many nodes */
} Tree;

static const D *srtc; /* for cmp_center: the item centers ... */
static int srtk;      /* ... and which coordinate to sort by */

/* cmp_center: qsort's comparison, by one coordinate of the item centers. */
static int cmp_center(const void *a, const void *b) {
    D x = srtc[3 * (*(int *)a) + srtk], y = srtc[3 * (*(int *)b) + srtk];
    return x < y ? -1 : x > y;
}

/* build: make the node for items id[s .. s+n-1], and all nodes below it.
   In:  lo, hi  each item's box; cen  its center; w  its weight, or NULL
   Out: returns the node's number */
static int build(Tree *t, const D *lo, const D *hi, const D *cen, const D *w,
                 int s, int n) {
    int k = t->nn++;
    Node *q = t->nd + k;
    for (int c = 0; c < 3; c++) {
        q->lo[c] = 1e300;
        q->hi[c] = -1e300;
    }
    q->w = 1e300;
    /* the box around the items, and (cl, ch) around their centers */
    D cl[3] = {1e300, 1e300, 1e300}, ch[3] = {-1e300, -1e300, -1e300};
    for (int i = s; i < s + n; i++) {
        int e = t->id[i];
        for (int c = 0; c < 3; c++) {
            q->lo[c] = fmin(q->lo[c], lo[3 * e + c]);
            q->hi[c] = fmax(q->hi[c], hi[3 * e + c]);
            cl[c] = fmin(cl[c], cen[3 * e + c]);
            ch[c] = fmax(ch[c], cen[3 * e + c]);
        }
        if (w) q->w = fmin(q->w, w[e]);
    }
    q->s = s;
    q->n = n;
    q->a = q->b = -1;
    if (n > 6) {
        /* split at the middle item, in the direction the centers spread
           the most */
        int c = 0;
        for (int j = 1; j < 3; j++)
            if (ch[j] - cl[j] > ch[c] - cl[c]) c = j;
        srtc = cen;
        srtk = c;
        qsort(t->id + s, n, sizeof(int), cmp_center);
        int m = n / 2;
        int a = build(t, lo, hi, cen, w, s, m);
        int b = build(t, lo, hi, cen, w, s + m, n - m);
        t->nd[k].a = a;
        t->nd[k].b = b;
    }
    return k;
}

/* tree_make: the tree over n boxes lo, hi, with weights w (or NULL). */
static void tree_make(Tree *t, const D *lo, const D *hi, int n, const D *w) {
    t->nn = 0;
    t->nd = 0;
    t->id = 0;
    if (!n) return;
    t->nd = grab(sizeof(Node) * (2 * n + 4));
    t->id = grab(sizeof(int) * n);
    D *c = grab(24L * n);
    for (int i = 0; i < n; i++) {
        t->id[i] = i;
        for (int k = 0; k < 3; k++)
            c[3 * i + k] = .5 * (lo[3 * i + k] + hi[3 * i + k]);
    }
    build(t, lo, hi, c, w, 0, n);
    free(c);
}

/* tree_free: free a tree's memory; the tree is empty after. */
static void tree_free(Tree *t) {
    free(t->nd);
    free(t->id);
    t->nd = 0;
    t->id = 0;
    t->nn = 0;
}

/* box_dist: the distance from p to node q's box; 0 inside it. */
static D box_dist(const Node *q, const D *p) {
    D s = 0;
    for (int c = 0; c < 3; c++) {
        D d = p[c] < q->lo[c] ? q->lo[c] - p[c]
              : p[c] > q->hi[c] ? p[c] - q->hi[c] : 0;
        s += d * d;
    }
    return sqrt(s);
}

/* =============================== The PLC ================================ */

static int nf, ns;   /* how many facets, segments */
static D *T;         /* facets: 9 coordinates each */
static D *Nf;        /* unit normal of each facet; same side for a patch */
static D *Vn;        /* smoothed normals at each facet's 3 vertices: the mean
                        over the facets of the same patch at that vertex */
static D *Sg, *Sd;   /* segments: 6 coordinates each; unit direction (0 0 0
                        for a corner, which is a segment of no length) */
static int *pat;     /* the patch each facet belongs to */
static int *Ma, *Mb; /* the material on the side a facet's own normal (from
                        the order of its vertices) points to; on the other */
static int *lid;     /* the line each segment belongs to; each corner has a
                        number of its own */
/* the vertices (cvor_vertices; 3D only, else 0) */
static int *Fv;      /* the 3 vertices of each facet */
static int *Sv;      /* the 2 vertices of each segment that gets balls */
static int *Voff, *Vf;   /* CSR: the facets at each vertex */
static int *Loff, *Vl;   /* CSR: the feature lines at each vertex ... */
static D *Vd;            /* ... and their directions there */
static Tree tf, ts;  /* trees over the facets and over the segments */
static D cth;        /* cosine of the "turn" angle, see Sig */
static int flat;     /* 1: 2D. Then Ma and Mb are the segments' materials: on
                        the right when going from its first end to its second,
                        and on the left (as extract / surfmesh has them) */

/* seg_dist: the distance from p to the segment a-b (to its nearest point,
   not to its vertices). A segment of no length is a point. */
static D seg_dist(const D *p, const D *a, const D *b) {
    D u[3] = {b[0] - a[0], b[1] - a[1], b[2] - a[2]};
    D v[3] = {p[0] - a[0], p[1] - a[1], p[2] - a[2]};
    D l = DOT(u, u), t = l > 0 ? DOT(u, v) / l : 0;
    t = t < 0 ? 0 : t > 1 ? 1 : t; /* stay between the two ends */
    D q[3] = {a[0] + t * u[0], a[1] + t * u[1], a[2] + t * u[2]};
    return dist(p, q);
}

/* tri_dist: the distance from p to facet f (to its nearest point, not to
   its vertices). */
static D tri_dist(const D *p, int f) {
    const D *t = T + 9 * f, *n = Nf + 3 * f;
    /* h: height of p over the facet's plane; q: p dropped onto the plane */
    D v[3] = {p[0] - t[0], p[1] - t[1], p[2] - t[2]};
    D h = DOT(v, n);
    D q[3] = {p[0] - h * n[0], p[1] - h * n[1], p[2] - h * n[2]};
    /* q is inside the facet if it is on the same side of all three edges */
    int in = 0, ou = 0;
    for (int e = 0; e < 3; e++) {
        const D *a = t + 3 * e, *b = t + 3 * ((e + 1) % 3);
        D x[3] = {b[0] - a[0], b[1] - a[1], b[2] - a[2]};
        D y[3] = {q[0] - a[0], q[1] - a[1], q[2] - a[2]};
        D c = (x[1] * y[2] - x[2] * y[1]) * n[0] +
              (x[2] * y[0] - x[0] * y[2]) * n[1] +
              (x[0] * y[1] - x[1] * y[0]) * n[2];
        if (c >= 0) in++;
        if (c <= 0) ou++;
    }
    if (in == 3 || ou == 3) return fabs(h);
    /* outside: the nearest of the three edges */
    return fmin(seg_dist(p, t, t + 3),
                fmin(seg_dist(p, t + 3, t + 6), seg_dist(p, t + 6, t)));
}

static D rtiny;      /* a radius below this, 1e-7 x the model's size: things
                        touch or cross that have no vertex there in common, or
                        nearly so. Then the sampling may never end, so it
                        stops: see too_small */

/* Where the sampling stopped at a ball smaller than rtiny, and why, for the
   message. */
static struct {
    D p[3], r, d; /* the ball; its distance to what limited its radius */
    int w[4];     /* what the ball is on, its number, what limited it, its
                     number. What: 0 nothing, 1 a facet, 2 a segment, 3 a
                     vertex, number -1: the one at p (a corner that limited
                     it is a segment of no length) */
} small;

/* free_geom: free what cvor_geom made. */
static void free_geom(void) {
    free(Vn); free(T); free(Nf); free(Sg); free(Sd); free(pat); free(lid);
    free(Ma); free(Mb);
    free(Fv); free(Sv); free(Voff); free(Vf); free(Loff); free(Vl); free(Vd);
    Vn = T = Nf = Sg = Sd = Vd = 0;
    pat = lid = Ma = Mb = Fv = Sv = Voff = Vf = Loff = Vl = 0;
    tree_free(&tf);
    tree_free(&ts);
    nf = ns = 0;
}

/* cvor_geom: take in the PLC and build the trees.
   In: nf_    how many facets
       tri    9 coordinates per facet
       nrm    3 per facet: its unit normal
       patch  1 per facet: its patch (a sheet bounded by feature lines)
       ns_    how many segments: feature edges, then the corners
       seg    6 per segment; a corner has both ends the same
       line   1 per segment: its line; each corner a number of its own
       costh  cosine of the turn angle
       vn     9 per facet: the smoothed normals at its vertices
       ma, mb 1 per facet (in 2D: per segment): its materials, see Ma and
              Mb; 0: outside
   nf_ = 0: a 2D model. Its segments must go the same way all along a line.
   All arrays are copied. */
void cvor_geom(int nf_, const D *tri, const D *nrm, const int *patch, int ns_,
               const D *seg, const int *line, D costh, const D *vn,
               const int *ma, const int *mb) {
    /* free the model before this one */
    free_geom();
    /* copy */
    nf = nf_;
    ns = ns_;
    cth = costh;
    flat = nf == 0;
    Vn = grab(72L * nf);
    memcpy(Vn, vn, 72L * nf);
    T = grab(72L * nf);
    memcpy(T, tri, 72L * nf);
    Nf = grab(24L * nf);
    memcpy(Nf, nrm, 24L * nf);
    pat = grab(4L * nf);
    memcpy(pat, patch, 4L * nf);
    long nm = flat ? ns : nf;
    Ma = grab(4L * nm);
    memcpy(Ma, ma, 4L * nm);
    Mb = grab(4L * nm);
    memcpy(Mb, mb, 4L * nm);
    Sg = grab(48L * ns + 8);
    memcpy(Sg, seg, 48L * ns);
    lid = grab(4L * ns + 4);
    memcpy(lid, line, 4L * ns);
    Sd = grab(24L * ns + 8);
    memset(Sd, 0, 24L * ns + 8);
    /* the facets' boxes and their tree */
    int m = nf > ns ? nf : ns;
    D *lo = grab(24L * m), *hi = grab(24L * m);
    for (int i = 0; i < nf; i++)
        for (int c = 0; c < 3; c++) {
            const D *t = T + 9 * i + c;
            lo[3 * i + c] = fmin(t[0], fmin(t[3], t[6]));
            hi[3 * i + c] = fmax(t[0], fmax(t[3], t[6]));
        }
    tree_make(&tf, lo, hi, nf, 0);
    /* the segments' boxes, directions and tree */
    for (int i = 0; i < ns; i++) {
        const D *a = Sg + 6 * i, *b = a + 3;
        D l = dist(a, b);
        for (int c = 0; c < 3; c++) {
            lo[3 * i + c] = fmin(a[c], b[c]);
            hi[3 * i + c] = fmax(a[c], b[c]);
            if (l > 0) Sd[3 * i + c] = (b[c] - a[c]) / l;
        }
    }
    tree_make(&ts, lo, hi, ns, 0);
    free(lo);
    free(hi);
    const Node *all = flat ? ts.nd : tf.nd;
    rtiny = 1e-7 * dist(all->lo, all->hi);
}

/* ray_up: the first facet straight above (x, y, z), below node k of the
   facets' tree. In/Out: best  how high above it is; f  the facet, or -1. */
static void ray_up(int k, D x, D y, D z, D *best, int *f) {
    const Node *q = tf.nd + k;
    if (x < q->lo[0] || x > q->hi[0] || y < q->lo[1] || y > q->hi[1] ||
        q->hi[2] < z || q->lo[2] - z >= *best)
        return;
    if (q->a < 0) {
        for (int i = q->s; i < q->s + q->n; i++) {
            const D *a = T + 9 * tf.id[i], *b = a + 3, *d = a + 6;
            /* the facet's shadow on the xy plane: is (x, y) in it? */
            D det = (b[1] - d[1]) * (a[0] - d[0]) +
                    (d[0] - b[0]) * (a[1] - d[1]);
            if (det == 0) continue;
            D l1 = ((b[1] - d[1]) * (x - d[0]) + (d[0] - b[0]) * (y - d[1])) /
                   det;
            D l2 = ((d[1] - a[1]) * (x - d[0]) + (a[0] - d[0]) * (y - d[1])) /
                   det;
            D l3 = 1 - l1 - l2;
            if (l1 < 0 || l2 < 0 || l3 < 0) continue;
            D h = l1 * a[2] + l2 * b[2] + l3 * d[2] - z;
            if (h < 0 || h >= *best) continue;
            *best = h;
            *f = tf.id[i];
        }
        return;
    }
    /* the lower child first */
    int a = q->a, b = q->b;
    if (tf.nd[b].lo[2] < tf.nd[a].lo[2]) {
        a = q->b;
        b = q->a;
    }
    ray_up(a, x, y, z, best, f);
    ray_up(b, x, y, z, best, f);
}

/* ray_up2: the same in 2D: the first segment straight above (x, y). */
static void ray_up2(int k, D x, D y, D *best, int *f) {
    const Node *q = ts.nd + k;
    if (x < q->lo[0] || x > q->hi[0] || q->hi[1] < y || q->lo[1] - y >= *best)
        return;
    if (q->a < 0) {
        for (int i = q->s; i < q->s + q->n; i++) {
            const D *a = Sg + 6 * ts.id[i], *b = a + 3;
            if (a[0] == b[0] || (x - a[0]) * (x - b[0]) > 0) continue;
            D h = a[1] + (b[1] - a[1]) * (x - a[0]) / (b[0] - a[0]) - y;
            if (h < 0 || h >= *best) continue;
            *best = h;
            *f = ts.id[i];
        }
        return;
    }
    ray_up2(q->a, x, y, best, f);
    ray_up2(q->b, x, y, best, f);
}

/* cvor_material: which material is each of n points in?
   In:  P      the points, 3 each, s numbers apart (3: end to end)
        hmean  the facets' mean edge length
   Out: out    the materials; 0: outside the model
   How: a ray straight up (2D: along y); the first facet or segment it meets
   tells, by its side that faces the point. The ray is moved sideways by about
   1e-9 of an edge, so that it does not run exactly along edges or through
   vertices. */
void cvor_material(long n, const D *P, int s, D hmean, int *out) {
    for (long i = 0; i < n; i++) {
        if (i % 4096 == 0) cvor_tell(i, n, i);
        const D *p = P + s * i;
        D best = 1e300;
        int f = -1;
        if (flat) {
            ray_up2(0, p[0] + 1.37e-9 * hmean, p[1], &best, &f);
            /* below a segment that goes to the right is its right side */
            out[i] = f < 0 ? 0 : Sg[6 * f] < Sg[6 * f + 3] ? Ma[f] : Mb[f];
            continue;
        }
        ray_up(0, p[0] + 1.37e-9 * hmean, p[1] + 2.11e-9 * hmean, p[2], &best,
               &f);
        out[i] = 0;
        if (f < 0) continue;
        const D *a = T + 9 * f, *b = a + 3, *d = a + 6;
        D nz = (b[0] - a[0]) * (d[1] - a[1]) - (b[1] - a[1]) * (d[0] - a[0]);
        out[i] = nz > 0 ? Mb[f] : Ma[f];
    }
}

/* ================= Distance to other sheets and lines ==================
   Sig says which smooth sheets and lines a point lies on. A facet is part
   of the point's own sheet if it is in the same patch AND its normal is
   turned less than the turn angle from the sheet's normal at the point.
   Every other facet counts as another surface, so a fold, the far side of
   a thin part and the other wall of a wedge are all found by the one rule.
   Lines: the same, with line numbers and directions. */
typedef struct {
    int np, nl;   /* how many sheets, lines */
    const int *p; /* each sheet's patch */
    const D *n;   /* each sheet's normal at the point */
    const int *l; /* each line's number */
    const D *d;   /* each line's direction at the point */
} Sig;

/* What the last radius_at measured the distance to: the facet's number; for
   segment e, -2 - e; -1 if nothing was near enough to matter. */
static int limit;
static D apart;      /* and that distance */

/* nearest_other: the distance from p to the nearest facet (seg = 0) or
   segment (seg = 1) that is not on one of the point's own sheets or lines.
   In:     t, k  the tree and the node to search (0 = all of it)
   In/Out: best  the nearest found so far; set it to how far to look
   Sets limit. */
static void nearest_other(const Tree *t, int k, const D *p, const Sig *s,
                          int seg, D *best) {
    const Node *q = t->nd + k;
    if (box_dist(q, p) >= *best) return; /* nothing nearer in this box */
    if (q->a < 0) {
        for (int i = q->s; i < q->s + q->n; i++) {
            int e = t->id[i], skip = 0;
            if (!seg) {
                for (int j = 0; j < s->np && !skip; j++)
                    if (s->p[j] == pat[e] &&
                        DOT(s->n + 3 * j, Nf + 3 * e) > cth)
                        skip = 1; /* the point's own sheet */
            } else {
                for (int j = 0; j < s->nl && !skip; j++)
                    if (s->l[j] == lid[e]) {
                        /* a line has no sense of direction in 3D: fabs.
                           In 2D it has one: a line that folds back is as
                           near to itself as to any other */
                        D c = DOT(s->d + 3 * j, Sd + 3 * e);
                        if (!flat) c = fabs(c);
                        /* no direction: a corner the point's line ends at */
                        if (c > cth || !DOT(Sd + 3 * e, Sd + 3 * e)) skip = 1;
                    }
            }
            if (skip) continue;
            D d = seg ? seg_dist(p, Sg + 6 * e, Sg + 6 * e + 3)
                      : tri_dist(p, e);
            if (d < *best) {
                *best = d;
                limit = seg ? -2 - e : e;
            }
        }
        return;
    }
    /* the nearer child first: it is likely to rule the other one out */
    D a = box_dist(t->nd + q->a, p), b = box_dist(t->nd + q->b, p);
    int first = a < b ? q->a : q->b, second = a < b ? q->b : q->a;
    nearest_other(t, first, p, s, seg, best);
    nearest_other(t, second, p, s, seg, best);
}

/* ========================== The size field h =========================== */

static D H0;         /* the largest h; the only one where h does not vary */
static int Hoct;     /* 1: h varies, ask LaGriT's octree; 0: h is H0 */
static D Hscale;     /* turns the octree's h into a ball radius (rho) */
static D frac;       /* radius <= frac * distance to other surfaces */
static D rmin;       /* no radius below this (0: no floor): h_floor */
static D Lip;        /* how fast radii may grow with distance; 0: any */

/* cvor_octree_h: h at a point, from LaGriT's octree (cvor_octree.cpp). */
double cvor_octree_h(double x, double y, double z);

/* cvor_size: take in the size field and the size rule's numbers.
   In: h            the largest radius (the only one, if oct = 0)
       fr, rm, lip  frac, rmin, Lip above
       oct          1: h comes from the octree that cvor_octree_build made
       scale        Hscale above */
void cvor_size(D h, D fr, D rm, D lip, int oct, D scale) {
    H0 = h;
    frac = fr;
    rmin = rm;
    Lip = lip;
    Hoct = oct;
    Hscale = scale;
}

/* h_at: h at p, as a ball radius. */
static D h_at(const D *p) {
    return Hoct ? Hscale * cvor_octree_h(p[0], p[1], p[2]) : H0;
}

/* ===================== The balls, in hash grids ========================
   Radii differ by a factor of 100 or more, so one grid of cells does not
   suit all balls. Each ball has a size class l, with
        2^(l-1) * b0 < radius <= 2^l * b0
   and each class has a grid with cells 2 * 2^l * b0 wide. A ball that covers
   p is then in p's cell or in the neighbors on the sides p is nearer to: 8
   cells in all. All grids share one hash table of chains. */

static int nb, mb;     /* how many balls; how many there is room for */
static D *B;           /* the balls: x y z radius */
static D *R0;          /* each ball's radius when it was made */
static int *bk;        /* its kind: 0 corner, 1 line, 2 facet */
static int *bsrc;      /* the corner, segment or facet it came from */
static int *blv;       /* its size class */
static int *bf;        /* 1: shrunk because the surface was missed (etol) */
static int *bn;        /* the next ball in its chain, or -1 */
static int *hh;        /* hash table: each chain's first ball, or -1 */
static long hm;        /* the table's size, a power of 2 */
static D b0;           /* the base length of the size classes */
static int lmin, lmax; /* the smallest and largest class in use */
static int lcount[256]; /* how many balls class l has: lcount[l + 64] */

static const D FLAG_GROW = .5; /* see grade_cap */
static int nflag; /* how many balls etol has shrunk */

/* The last cvor_triples' shrunk balls: the box around each one's old extent.
   Everything outside these boxes is still covered, so a repair round only
   looks inside them. */
static int nR = -1;  /* how many; -1: no cvor_triples yet, look everywhere */
static D *Rb;        /* 6 each: low corner, high corner */
static Tree tR;      /* a tree over the boxes */

/* cell_key: the hash number of cell (i, j, k) of class l's grid. Different
   cells can share a number, so a search must also test the distance. */
static uint64_t cell_key(int l, long i, long j, long k) {
    uint64_t x = (uint64_t)(l + 200) * 0x9E3779B97F4A7C15ULL;
    x ^= (uint64_t)i * 0xC2B2AE3D27D4EB4FULL;
    x = (x << 31 | x >> 33) * 0x165667B19E3779F9ULL;
    x ^= (uint64_t)j * 0x85EBCA77C2B2AE63ULL;
    x = (x << 29 | x >> 35) * 0x9E3779B97F4A7C15ULL;
    x ^= (uint64_t)k * 0xD6E8FEB86659FD93ULL;
    x ^= x >> 32;
    x *= 0xD6E8FEB86659FD93ULL;
    return x ^ x >> 29;
}

/* cell_size: how wide class l's cells are. */
static D cell_size(int l) { return ldexp(b0, l + 1); }

/* link_ball: put ball i in its cell's chain. */
static void link_ball(int i) {
    D c = cell_size(blv[i]);
    uint64_t h = cell_key(blv[i], floor(B[4 * i] / c), floor(B[4 * i + 1] / c),
                          floor(B[4 * i + 2] / c)) & (hm - 1);
    bn[i] = hh[h];
    hh[h] = i;
}

/* cvor_reset: remove all balls. In: base, the largest radius to expect. */
void cvor_reset(D base) {
    nb = 0;
    nflag = 0;
    small.w[0] = 0;
    nR = -1;
    b0 = base;
    lmin = 99;
    lmax = -99;
    memset(lcount, 0, sizeof lcount);
    if (!hh) {
        hm = 1 << 16;
        hh = grab(4 * hm);
    }
    memset(hh, 255, 4 * hm); /* every entry -1 */
}

/* add_ball: add a ball.
   In:  p, r  center and radius; kind, src: see bk and bsrc
   Out: returns its number */
static int add_ball(const D *p, D r, int kind, int src) {
    if (nb == mb) { /* no room: double it */
        mb = mb ? 2 * mb : 4096;
        B = more(B, 32L * mb);
        R0 = more(R0, 8L * mb);
        bk = more(bk, 4L * mb);
        bf = more(bf, 4L * mb);
        bn = more(bn, 4L * mb);
        blv = more(blv, 4L * mb);
        bsrc = more(bsrc, 4L * mb);
    }
    int i = nb++;
    memcpy(B + 4 * i, p, 24);
    B[4 * i + 3] = r;
    R0[i] = r;
    bk[i] = kind;
    bf[i] = 0;
    bsrc[i] = src;
    int l = (int)ceil(log2(r / b0) - 1e-12); /* its size class */
    if (l < -60) l = -60;
    blv[i] = l;
    lcount[l + 64]++;
    if (l < lmin) lmin = l;
    if (l > lmax) lmax = l;
    if (nb > hm / 2) { /* the table is half full: 4 times larger */
        hm *= 4;
        hh = more(hh, 4 * hm);
        memset(hh, 255, 4 * hm);
        for (int j = 0; j < nb; j++) link_ball(j);
    } else
        link_ball(i);
    return i;
}

/* cover: is p inside a ball?
   In:  fs, fl  inside means nearer to the center than fs x radius for a
                facet ball, fl x radius for a corner or line ball. Below 1
                asks for p to be well inside; 0 leaves that kind out
        x, nx   balls to leave out
   Out: returns the first such ball found, or -1 */
static int cover(const D *p, D fs, D fl, const int *x, int nx) {
    for (int l = lmin; l <= lmax; l++) {
        if (!lcount[l + 64]) continue; /* no ball of this class */
        D c = cell_size(l);
        long lo[3];
        /* the first of the two cells in each direction: floor(p - half) */
        for (int y = 0; y < 3; y++) lo[y] = (long)floor(p[y] / c - .5);
        for (int o = 0; o < 8; o++)
            for (int q = hh[cell_key(l, lo[0] + (o & 1), lo[1] + (o >> 1 & 1),
                                     lo[2] + (o >> 2)) & (hm - 1)];
                 q >= 0; q = bn[q]) {
                if (blv[q] != l) continue; /* another class's cell */
                D f = (bk[q] < 2 ? fl : fs) * B[4 * q + 3];
                D u = p[0] - B[4 * q], v = p[1] - B[4 * q + 1],
                  w = p[2] - B[4 * q + 2];
                if (u * u + v * v + w * w < f * f) {
                    int s = 0;
                    for (int y = 0; y < nx; y++)
                        if (x[y] == q) s = 1;
                    if (!s) return q;
                }
            }
    }
    return -1;
}

/* grade_cap: lower r so that it is at most (radius of q) + g * (distance to
   q) for the balls q near p. g is Lip for all balls (0, the default: no
   limit); and FLAG_GROW for the balls that etol has shrunk, so that the
   gap beside one is not filled by a ball as large as it was.
   In: p, r.  Out: returns the new r */
static D grade_cap(const D *p, D r) {
    if (Lip <= 0 && !nflag) return r;
    for (int l = lmin; l <= lmax; l++) {
        D c = cell_size(l);
        if (!lcount[l + 64]) continue;
        D rr = fmin(r / (Lip > 0 ? fmin(Lip, FLAG_GROW) : FLAG_GROW), 2 * c);
        long lo[3], hi[3];
        for (int y = 0; y < 3; y++) {
            lo[y] = floor((p[y] - rr) / c);
            hi[y] = floor((p[y] + rr) / c);
        }
        for (long i = lo[0]; i <= hi[0]; i++)
        for (long j = lo[1]; j <= hi[1]; j++)
        for (long k = lo[2]; k <= hi[2]; k++)
            for (int q = hh[cell_key(l, i, j, k) & (hm - 1)]; q >= 0; q = bn[q])
                if (blv[q] == l && (Lip > 0 || bf[q])) {
                    D g = bf[q] ? FLAG_GROW : Lip;
                    r = fmin(r, B[4 * q + 3] + g * dist(p, B + 4 * q));
                }
    }
    return r;
}

/* radius_at: THE SIZE RULE: min(h, frac x distance to other surfaces and
   lines), not below rmin.
   In: p, a point of the PLC; s, the sheets and lines it lies on.
   Sets limit and apart */
static D radius_at(const D *p, const Sig *s) {
    limit = -1;
    D h = h_at(p), b = h / frac; /* farther than b does not matter */
    if (nf) nearest_other(&tf, 0, p, s, 0, &b);
    if (ns) nearest_other(&ts, 0, p, s, 1, &b);
    apart = b;
    D r = fmin(h, frac * b);
    return fmax(r, rmin);
}

/* cvor_cap: radius_at for Fortran: the ball radius at p, on np sheets (patches
   pp, normals n) and nl lines (numbers l, directions d). */
D cvor_cap(const D *p, int np, const int *pp, const D *n, int nl, const int *l,
         const D *d) {
    Sig s = {np, nl, pp, n, l, d};
    return radius_at(p, &s);
}

/* ============================== Sampling ================================ */

/* too_small: a ball at p, on what (see small) number i, with radius r: is it
   too small? Call it after radius_at, before limit changes. The first one
   found is kept: the others only follow from it. */
static int too_small(const D *p, D r, int what, int i) {
    if (r >= rtiny) return 0;
    if (small.w[0]) return 1;
    memcpy(small.p, p, 24);
    small.r = r;
    small.d = apart;
    small.w[0] = what;
    small.w[1] = i;
    small.w[2] = small.w[3] = 0;
    if (limit == -1 || frac * apart >= rtiny)
        return 1; /* not near anything: the size asked for is that small */
    small.w[2] = limit < 0 ? 2 : 1;
    small.w[3] = limit < 0 ? -2 - limit : limit;
    return 1;
}

/* cvor_corners: a ball at every corner.
   In: n, X         how many corners; their coordinates
       po, pp, pn   CSR lists: the patch and normal of each facet at the
                    corner
       lo, ll, ld   CSR lists: the number and direction of each line that
                    ends there, and the corner's own number
   One that is too small is only noted: cvor_lines and cvor_facets stop at
   the balls beside it. */
void cvor_corners(int n, const D *X, const int *po, const int *pp, const D *pn,
                const int *lo, const int *ll, const D *ld) {
    for (int i = 0; i < n; i++) {
        Sig s = {po[i + 1] - po[i], lo[i + 1] - lo[i], pp + po[i],
                 pn + 3 * po[i],    ll + lo[i],        ld + 3 * lo[i]};
        D r = radius_at(X + 3 * i, &s);
        too_small(X + 3 * i, r, 3, -1);
        add_ball(X + 3 * i, r, 0, i);
    }
}

/* cvor_small: small for Fortran. o: p, r, d; w: as there, numbers from 0.
   A segment that a ball is on is one of cvor_lines; one that limited it is
   one of cvor_geom. */
void cvor_small(D *o, int *w) {
    memcpy(o, small.p, 24);
    o[3] = small.r;
    o[4] = small.d;
    memcpy(w, small.w, 16);
}

/* copy: the n bytes at a, in memory of its own. */
static void *copy(const void *a, long n) {
    void *q = grab(n + 8); /* + 8: never none */
    memcpy(q, a, n);
    return q;
}

/* cvor_vertices: which facets, segments and lines meet at the vertices, for
   vertex_ball. After cvor_geom; not in 2D.
   In: nv        how many vertices
       fv        3 per facet: its vertices, from 0
       voff, vf  CSR lists: the facets at each vertex
       loff, vl  CSR lists: the number of the line of each feature edge at
                 each vertex; vd: that edge's direction
       n, sv     the segments that cvor_lines will get, 2 vertices each */
void cvor_vertices(int nv, const int *fv, const int *voff, const int *vf,
                   const int *loff, const int *vl, const D *vd, int n,
                   const int *sv) {
    Fv = copy(fv, 12L * nf);
    Voff = copy(voff, 4L * (nv + 1));
    Vf = copy(vf, 4L * voff[nv]);
    Loff = copy(loff, 4L * (nv + 1));
    Vl = copy(vl, 4L * loff[nv]);
    Vd = copy(vd, 24L * loff[nv]);
    Sv = copy(sv, 8L * n);
}

/* vertex_ball: call it when a ball is about to be made at a point, right
   after radius_at. Where the surface is rough or comes to a point, a facet can
   touch a vertex of the point's own facet or segment and yet be turned so far
   that it counts as another surface. The nearer the points get to that vertex,
   the smaller their balls, down to nothing. A ball centered on the vertex ends
   that, for all facets there are its own sheets. So: if the facet that limited
   the radius (limit) touches such a vertex, and the vertex is not well inside
   a ball, it gets one.
   Well inside, not just inside: near the edge of a ball there would be points
   outside it as near to the vertex as you like.
   In:  own, n  the vertices of the point's facet (3) or segment (2)
        fs      see cover: how far inside a facet ball is well inside. 0 for a
                segment, which needs balls of its own
   Out: returns 1 if it made a ball: then look at the point again. limit and
        apart are still those of the point */
static int vertex_ball(const int *own, int n, D fs) {
    static const D deep = .9;
    int e = limit, made = 0;
    D d = apart;
    if (e < 0) return 0;
    for (int i = 0; i < n; i++) {
        int v = own[i], c = 0;
        while (c < 3 && Fv[3 * e + c] != v) c++;
        if (c == 3) continue; /* the facet does not touch this vertex */
        const D *x = T + 9 * e + 3 * c;
        if (cover(x, fs, deep, 0, 0) >= 0) continue;
        /* what the vertex lies on: all its facets, all its lines */
        int m = Voff[v + 1] - Voff[v];
        int *p = grab(4L * m);
        D *no = grab(24L * m);
        for (int j = 0; j < m; j++) {
            int f = Vf[Voff[v] + j];
            p[j] = pat[f];
            memcpy(no + 3 * j, Nf + 3 * f, 24);
        }
        Sig s = {m, Loff[v + 1] - Loff[v], p, no, Vl + Loff[v],
                 Vd + 3 * Loff[v]};
        D r = grade_cap(x, radius_at(x, &s));
        free(p);
        free(no);
        /* something else touches the vertex: then the balls near it get
           smaller and smaller, and the caller stops */
        if (too_small(x, r, 3, v)) continue;
        add_ball(x, r, 0, -1);
        made = 1;
    }
    limit = e; /* as it was for the point */
    apart = d;
    return made;
}

typedef struct { D a[3], b[3]; } Piece1; /* a piece of a segment */

/* cvor_lines: cover the feature lines with balls. Safe to call again: it only
   adds balls where there is a gap (after cvor_triples has shrunk some).
   In:  n, seg       how many segments; 6 coordinates each
        po, pp, pn   CSR lists: patches and normals at each segment
        lo, ll, ld   CSR lists: its line and direction, and the corners the
                     line ends at
        be           a new center must be outside every line or corner ball
                     shrunk to be x its radius
        g            a piece is done when it is inside one ball shrunk to
                     g x its radius (be < g < 1), so that neighbors overlap
        maxb         stop when there are more balls than this
   Out: returns how many balls it added; negative if it stopped, at maxb or
        at a ball smaller than rtiny
   Facet balls do not count: a line needs balls of its own, centered on it.
   How: first walk along each segment, each new ball centered where the one
   before ends. Then check by halving the segment: a piece that is not well
   inside one ball gets a ball or is halved again. */
long cvor_lines(int n, const D *seg, const int *po, const int *pp, const D *pn,
              const int *lo, const int *ll, const D *ld, D be, D g,
              long maxb) {
    long cap = 4096, add = 0;
    Piece1 *st = grab(cap * sizeof(Piece1)); /* the pieces still to do */
    for (int i = 0; i < n; i++) {
        Sig s = {po[i + 1] - po[i], lo[i + 1] - lo[i], pp + po[i],
                 pn + 3 * po[i],    ll + lo[i],        ld + 3 * lo[i]};
        const D *a = seg + 6 * i, *b = a + 3;
        D L = dist(a, b);
        /* 1. the walk: t is how far along the segment we are */
        D t = 0;
        int it = 0;
        while (t <= L && it++ < 1000000) {
            D p[3];
            for (int c = 0; c < 3; c++) p[c] = a[c] + (b[c] - a[c]) * t / L;
            int q = cover(p, 0, 1 - 1e-9, 0, 0);
            if (q < 0) { /* p is not covered: a ball here */
                D r = grade_cap(p, radius_at(p, &s));
                if (Sv && vertex_ball(Sv + 2 * i, 2, 0)) {
                    add++;
                    continue; /* p again */
                }
                q = add_ball(p, r, 1, i);
                add++;
                if (too_small(p, r, 2, i) || nb > maxb) {
                    free(st);
                    return -add;
                }
            }
            /* go to where ball q ends: m is the way to the point of the
               line nearest its center, sqrt(w) from there to its sphere */
            D u[3] = {(b[0] - a[0]) / L, (b[1] - a[1]) / L, (b[2] - a[2]) / L};
            D v[3] = {B[4 * q] - p[0], B[4 * q + 1] - p[1],
                      B[4 * q + 2] - p[2]};
            D m = DOT(u, v), d2 = DOT(v, v) - m * m,
              w = B[4 * q + 3] * B[4 * q + 3] - d2;
            D e = m + sqrt(fmax(w, 0));
            t += fmax(e, 1e-7 * B[4 * q + 3]) * (1 + 1e-9); /* always moves */
        }
        /* 2. the check */
        long k = 0;
        memcpy(st[0].a, a, 24);
        memcpy(st[0].b, b, 24);
        k = 1;
        while (k) {
            Piece1 x = st[--k];
            D m[3]; /* the piece's middle */
            for (int c = 0; c < 3; c++) m[c] = .5 * (x.a[c] + x.b[c]);
            int q = cover(m, 0, g, 0, 0);
            if (q >= 0 && dist(x.a, B + 4 * q) < g * B[4 * q + 3] &&
                dist(x.b, B + 4 * q) < g * B[4 * q + 3])
                continue; /* all of it is well inside ball q: done */
            q = cover(m, 0, be, 0, 0);
            if (q < 0) {
                D r = grade_cap(m, radius_at(m, &s));
                if (Sv && vertex_ball(Sv + 2 * i, 2, 0)) {
                    add++;
                    st[k++] = x; /* this piece again */
                    continue;
                }
                add_ball(m, r, 1, i);
                add++;
                if (too_small(m, r, 2, i) || nb > maxb) {
                    free(st);
                    return -add;
                }
            }
            if (k + 2 >= cap) {
                cap *= 2;
                st = more(st, cap * sizeof(Piece1));
            }
            /* look at both halves */
            memcpy(st[k].a, x.a, 24);
            memcpy(st[k++].b, m, 24);
            memcpy(st[k].a, m, 24);
            memcpy(st[k++].b, x.b, 24);
        }
    }
    free(st);
    return add;
}

typedef struct { D v[9]; int f; } Piece2; /* a triangular piece of facet f */

/* in_ball: is the whole triangle v inside ball q shrunk to g x its radius?
   (A ball is convex: its three vertices are enough.) */
static int in_ball(const D *v, int q, D g) {
    D r = g * B[4 * q + 3];
    return dist(v, B + 4 * q) <= r && dist(v + 3, B + 4 * q) <= r &&
           dist(v + 6, B + 4 * q) <= r;
}

/* piece_done: is the triangle v inside one facet ball shrunk to g x its
   radius, or inside one corner or line ball? In: z  a point inside v (such
   a ball must cover it). Looks at every ball around z, not only the first:
   the sooner a piece is done, the fewer pieces there are. */
static int piece_done(const D *v, const D *z, D g) {
    for (int l = lmin; l <= lmax; l++) {
        if (!lcount[l + 64]) continue;
        D c = cell_size(l);
        long lo[3];
        for (int y = 0; y < 3; y++) lo[y] = (long)floor(z[y] / c - .5);
        for (int o = 0; o < 8; o++)
            for (int q = hh[cell_key(l, lo[0] + (o & 1), lo[1] + (o >> 1 & 1),
                                     lo[2] + (o >> 2)) & (hm - 1)];
                 q >= 0; q = bn[q])
                if (blv[q] == l && dist(z, B + 4 * q) < B[4 * q + 3] &&
                    in_ball(v, q, bk[q] < 2 ? 1 : g))
                    return 1;
    }
    return 0;
}

/* touches: does the box lo-hi meet a box of tree t, below node k? R: the
   boxes that t is over, 6 each: low corner, high corner. */
static int touches(const Tree *t, const D *R, int k, const D *lo,
                   const D *hi) {
    const Node *q = t->nd + k;
    for (int c = 0; c < 3; c++)
        if (q->lo[c] > hi[c] || q->hi[c] < lo[c]) return 0;
    if (q->a >= 0)
        return touches(t, R, q->a, lo, hi) || touches(t, R, q->b, lo, hi);
    for (int i = q->s; i < q->s + q->n; i++) {
        const D *b = R + 6 * t->id[i];
        if (b[0] <= hi[0] && b[1] <= hi[1] && b[2] <= hi[2] &&
            b[3] >= lo[0] && b[4] >= lo[1] && b[5] >= lo[2])
            return 1;
    }
    return 0;
}

/* sheet_normal: the smooth sheet's normal at p, interpolated from the
   smoothed normals at the vertices. With the facet's own normal alone the
   size rule would follow the triangulation: where facets fan around a vertex,
   neighbors can be turned past the limit, and the size drops to nothing.
   In: f, p  the facet and a point of it.  Out: sn  the unit normal */
static void sheet_normal(int f, const D *p, D *sn) {
    const D *t = T + 9 * f;
    D e0[3], e1[3], e2[3];
    for (int c = 0; c < 3; c++) {
        e0[c] = t[3 + c] - t[c];
        e1[c] = t[6 + c] - t[c];
        e2[c] = p[c] - t[c];
    }
    /* p = vertex 0 + b1 * e0 + b2 * e1 */
    D a = DOT(e0, e0), b = DOT(e0, e1), d = DOT(e1, e1), y = DOT(e2, e0),
      z = DOT(e2, e1), de = a * d - b * b;
    D b1 = de > 0 ? (d * y - b * z) / de : 0,
      b2 = de > 0 ? (a * z - b * y) / de : 0;
    const D *vn = Vn + 9 * f;
    for (int c = 0; c < 3; c++)
        sn[c] = (1 - b1 - b2) * vn[c] + b1 * vn[3 + c] + b2 * vn[6 + c];
    D l = sqrt(DOT(sn, sn));
    if (l < 1e-6)
        memcpy(sn, Nf + 3 * f, 24); /* they cancel: the facet's own */
    else
        for (int c = 0; c < 3; c++) sn[c] /= l;
}

/* tri_area: the area of the triangle v. */
static D tri_area(const D *v) {
    D a[3], b[3];
    for (int c = 0; c < 3; c++) {
        a[c] = v[3 + c] - v[c];
        b[c] = v[6 + c] - v[c];
    }
    D x = a[1] * b[2] - a[2] * b[1], y = a[2] * b[0] - a[0] * b[2],
      z = a[0] * b[1] - a[1] * b[0];
    return .5 * sqrt(x * x + y * y + z * z);
}

/* cvor_facets: cover the surfaces with balls. Safe to call again, as
   cvor_lines.
   In:  be    where only small gaps are left, a new center may be inside a
              facet ball, but not nearer than be x its radius. It is never
              inside a corner or line ball
        g     a piece is done when it is inside one facet ball shrunk to
              g x its radius, or inside a corner or line ball
        maxb  stop when there are more balls than this
   Out: returns how many balls it added; negative if it stopped, as
        cvor_lines
   How: start with the whole facets as pieces. In each pass, in random order,
   drop the pieces that are done; try one random point in each of the others
   and put a ball there if it is not covered; cut what is left in 4 for the
   next pass. After cvor_triples has shrunk balls, only pieces that touch the
   old extent of one of those can have a gap: the others are dropped at once.
   It ends because small pieces near a ball are either inside it
   or far enough from its center for a new ball. */
long cvor_facets(D be, D g, long maxb) {
    long n = nf, add = 0;
    /* progress: the area that is done, of all */
    D area = 0, whole = 0;
    for (int i = 0; i < nf; i++) whole += tri_area(T + 9 * i);
    Piece2 *A = grab((n + 1) * sizeof(Piece2)); /* this pass's pieces */
    for (int i = 0; i < nf; i++) {
        memcpy(A[i].v, T + 9 * i, 72);
        A[i].f = i;
    }
    while (n) {
        /* random order, so that the input's order leaves no pattern */
        for (long i = n - 1; i > 0; i--) {
            long j = (long)(rnd() * (i + 1));
            Piece2 t = A[i];
            A[i] = A[j];
            A[j] = t;
        }
        long m = 0;
        Piece2 *C = grab((4 * n + 4) * sizeof(Piece2)); /* the next pass's */
        for (long i = 0; i < n; i++) {
            Piece2 *x = A + i;
            if (i % 256 == 0)
                cvor_tell((long)(1e6 * area / whole), 1000000, nb);
            /* counted as done; taken back below if it is cut */
            D piece = tri_area(x->v);
            area += piece;
            if (nR >= 0) { /* a repair round: away from every shrunk ball? */
                D lo[3], hi[3];
                for (int c = 0; c < 3; c++) {
                    lo[c] = fmin(x->v[c], fmin(x->v[3 + c], x->v[6 + c]));
                    hi[c] = fmax(x->v[c], fmax(x->v[3 + c], x->v[6 + c]));
                }
                if (nR == 0 || !touches(&tR, Rb, 0, lo, hi)) continue;
            }
            /* done? look for a ball around the middle that holds it all */
            D z[3];
            for (int c = 0; c < 3; c++)
                z[c] = (x->v[c] + x->v[3 + c] + x->v[6 + c]) / 3;
            if (piece_done(x->v, z, g)) continue;
            /* dm: the piece's longest edge */
            D dm = fmax(dist(x->v, x->v + 3),
                        fmax(dist(x->v + 3, x->v + 6), dist(x->v, x->v + 6)));
            /* p: a random point in it, all points equally likely */
            D u = rnd(), w = rnd(), p[3];
            if (u + w > 1) {
                u = 1 - u;
                w = 1 - w;
            }
            for (int c = 0; c < 3; c++)
                p[c] = x->v[c] + u * (x->v[3 + c] - x->v[c]) +
                       w * (x->v[6 + c] - x->v[c]);
            /* ok: p may be a center. While pieces are large only uncovered
               points may, which spaces the balls well */
            int q = cover(p, 1, 1, 0, 0);
            int ok = q < 0;
            if (!ok && dm < .3 * B[4 * q + 3]) ok = cover(p, be, 1, 0, 0) < 0;
            if (ok) {
                int f = x->f;
                D sn[3];
                sheet_normal(f, p, sn);
                /* its sheet has two normals here: the smooth one, and the
                   facet's own. Where the surface is rough or steep they can
                   differ by more than the turn angle, and without its own
                   the facet would be another surface, 0 away */
                D no[6];
                memcpy(no, sn, 24);
                memcpy(no + 3, Nf + 3 * f, 24);
                int pp[2] = {pat[f], pat[f]};
                Sig s = {2, 0, pp, no, 0, 0};
                D r = grade_cap(p, radius_at(p, &s));
                add++;
                if (!vertex_ball(Fv + 3 * f, 3, .9)) {
                    q = add_ball(p, r, 2, f);
                    if (too_small(p, r, 1, f) || nb > maxb) {
                        free(A);
                        free(C);
                        return -add;
                    }
                    if (in_ball(x->v, q, g)) continue;
                } /* else: cut the piece; its parts are looked at again */
            } else if (dm < .01 * B[4 * q + 3])
                continue; /* a sliver along a line ball's edge: leave it. A
                             hole that is left there is found by cvor_holes */
            area -= piece;
            /* cut it in 4 at the middles M of its edges */
            D M[9];
            for (int e = 0; e < 3; e++)
                for (int c = 0; c < 3; c++)
                    M[3 * e + c] = .5 * (x->v[3 * e + c] +
                                         x->v[3 * ((e + 1) % 3) + c]);
            D V[4][9];
            for (int e = 0; e < 3; e++) { /* one at each vertex ... */
                memcpy(V[e], x->v + 3 * e, 24);
                memcpy(V[e] + 3, M + 3 * e, 24);
                memcpy(V[e] + 6, M + 3 * ((e + 2) % 3), 24);
            }
            memcpy(V[3], M, 72); /* ... and the middle one */
            for (int e = 0; e < 4; e++) {
                memcpy(C[m].v, V[e], 72);
                C[m++].f = x->f;
            }
        }
        free(A);
        A = C;
        n = m;
    }
    free(A);
    return add;
}

/* ================================ Holes ================================= */

/* meeting: the balls that meet ball i, but only those of its own and larger
   classes, and of its own class only later ones. So each pair is found once,
   from its smaller ball. Never look the other way, from a large ball for small
   ones: among balls 1e5 times smaller its box has 1e15 of their cells.
   Out: N  their numbers (room for nb); returns how many */
static int meeting(int i, int *N) {
    const D *p = B + 4 * i;
    int n = 0;
    for (int l = blv[i]; l <= lmax; l++) {
        if (!lcount[l + 64]) continue; /* no ball of this class */
        D c = cell_size(l), rr = p[3] + .5 * c; /* radius <= c / 2 */
        long lo[3], hi[3];
        for (int y = 0; y < 3; y++) {
            lo[y] = floor((p[y] - rr) / c);
            hi[y] = floor((p[y] + rr) / c);
        }
        for (long a = lo[0]; a <= hi[0]; a++)
        for (long b = lo[1]; b <= hi[1]; b++)
        for (long d = lo[2]; d <= hi[2]; d++)
            for (int q = hh[cell_key(l, a, b, d) & (hm - 1)]; q >= 0;
                 q = bn[q])
                if (blv[q] == l && (l > blv[i] || q > i) &&
                    dist(p, B + 4 * q) < p[3] + B[4 * q + 3]) {
                    /* two cells can share a chain: not twice */
                    int s = 0;
                    for (int y = 0; y < n; y++)
                        if (N[y] == q) s = 1;
                    if (!s) N[n++] = q;
                }
    }
    return n;
}

static int *Fb;      /* the facets found by facets_in */
static long nFb, mFb; /* how many; how many there is room for */

/* facets_in: add the facets whose own box meets the box lo-hi to the list Fb.
   In: k  the node of the facets' tree to search (0 = all of it) */
static void facets_in(int k, const D *lo, const D *hi) {
    const Node *q = tf.nd + k;
    for (int c = 0; c < 3; c++)
        if (q->lo[c] > hi[c] || q->hi[c] < lo[c]) return;
    if (q->a >= 0) {
        facets_in(q->a, lo, hi);
        facets_in(q->b, lo, hi);
        return;
    }
    for (int i = q->s; i < q->s + q->n; i++) {
        int f = tf.id[i], out = 0;
        const D *t = T + 9 * f;
        for (int c = 0; c < 3; c++)
            if (fmin(t[c], fmin(t[3 + c], t[6 + c])) > hi[c] ||
                fmax(t[c], fmax(t[3 + c], t[6 + c])) < lo[c])
                out = 1;
        if (out) continue;
        if (nFb == mFb) {
            mFb = mFb ? 2 * mFb : 256;
            Fb = more(Fb, 4 * mFb);
        }
        Fb[nFb++] = f;
    }
}

/* pair_on_facets: where the spheres of balls i and j cross each other on the
   surfaces and no third ball covers the point: the corners of holes.
   In:     in, R  only where one of the boxes R is, with their tree in (0:
                 everywhere)
   In/Out: H, n, room  the list of corners: x y z and the facet's number */
static void pair_on_facets(int i, int j, const Tree *in, const D *R, D **H,
                           long *n, long *room) {
    const D *p = B + 4 * i, *b = B + 4 * j;
    D w[3], L = dist(p, b); /* w: the way from i to j */
    if (L < 1e-14 * p[3]) return;
    for (int c = 0; c < 3; c++) w[c] = (b[c] - p[c]) / L;
    /* the circle where the spheres cross: middle m, radius squared h2 */
    D t = .5 * (L + (p[3] * p[3] - b[3] * b[3]) / L), h2 = p[3] * p[3] - t * t;
    if (h2 <= 0) return;
    D m[3], lo[3], hi[3]; /* the circle's box */
    for (int c = 0; c < 3; c++) {
        m[c] = p[c] + t * w[c];
        D e = sqrt(h2 * fmax(0, 1 - w[c] * w[c]));
        lo[c] = m[c] - e;
        hi[c] = m[c] + e;
    }
    if (in && !touches(in, R, 0, lo, hi)) return;
    nFb = 0;
    facets_in(0, lo, hi);
    for (long z = 0; z < nFb; z++) {
        int f = Fb[z];
        const D *q = Nf + 3 * f, *v = T + 9 * f;
        /* the facet's plane cuts the circle's plane in a line: its point
           nearest to m is m + s g, and it runs along u */
        D qw = DOT(q, w), g[3], d = 0;
        for (int c = 0; c < 3; c++) {
            g[c] = q[c] - qw * w[c];
            d += (v[c] - m[c]) * q[c];
        }
        D gg = DOT(g, g);
        if (gg < 1e-20) continue; /* the planes are parallel */
        D s = d / gg, r2 = h2 - s * s * gg;
        if (r2 <= 0) continue; /* the line misses the circle */
        D u[3] = {w[1] * g[2] - w[2] * g[1], w[2] * g[0] - w[0] * g[2],
                  w[0] * g[1] - w[1] * g[0]};
        D k = sqrt(r2 / DOT(u, u));
        for (int e = -1; e <= 1; e += 2) {
            D x[3];
            for (int c = 0; c < 3; c++) x[c] = m[c] + s * g[c] + e * k * u[c];
            if (tri_dist(x, f) > 1e-9 * p[3]) continue; /* not on the facet */
            /* a point that four spheres share is no hole: 1 + 1e-9 */
            int two[2] = {i, j};
            if (cover(x, 1 + 1e-9, 1 + 1e-9, two, 2) >= 0) continue;
            if (*n == *room) {
                *room = *room ? 2 * *room : 256;
                *H = more(*H, 32L * *room);
            }
            memcpy(*H + 4 * *n, x, 24);
            (*H)[4 * (*n)++ + 3] = f;
        }
    }
}

/* cvor_holes: put a ball in every hole that cvor_facets has left. Call it
   after cvor_facets (in 2D there are no facets, and it does nothing).
   cvor_facets tries random points, and gives up on a piece that is small next
   to the ball around its point. So a hole smaller than that can be left,
   beside corner and line balls. However small it is, the seeds around it are
   missing or all on one side of the surface, and a cell sticks out there by
   about its own size.
   This looks at no random points. The edge of a hole is made of arcs of
   spheres, and where two arcs meet, two spheres cross on the surface. So there
   is no hole if each such point is inside a third ball; and a point that is
   not is the corner of a hole, and gets a ball.
   In:  maxb  stop when there are more balls than this
   Out: returns how many balls it added; negative if it stopped, as
        cvor_lines */
long cvor_holes(long maxb) {
    long add = 0, n = 0, room = 0;
    D *H = 0; /* the corners */
    int *N = 0;
    /* Where to look: after cvor_triples has shrunk balls, only what touches
       the old extent of one of those can have a hole (nR < 0: this is the
       first time, everywhere). Then again around the balls added here. */
    const Tree *t = nR < 0 ? 0 : &tR;
    const D *R = Rb;
    Tree tn = {0};
    D *Rn = 0;
    if (!nf || nR == 0) return 0;
    for (int from = 0, to = nb; from < to; from = to, to = nb) {
        if (from > 0) {
            /* the boxes of the balls added last, from on */
            int m = to - from;
            D *lo = grab(24L * m), *hi = grab(24L * m);
            Rn = more(Rn, 48L * m);
            for (int i = 0; i < m; i++)
                for (int c = 0; c < 3; c++) {
                    const D *p = B + 4 * (from + i);
                    Rn[6 * i + c] = lo[3 * i + c] = p[c] - p[3];
                    Rn[6 * i + 3 + c] = hi[3 * i + c] = p[c] + p[3];
                }
            tree_free(&tn);
            tree_make(&tn, lo, hi, m, 0);
            free(lo);
            free(hi);
            t = &tn;
            R = Rn;
        }
        N = more(N, 4L * nb);
        n = 0;
        for (int i = 0; i < to; i++) {
            if (t) {
                const D *p = B + 4 * i;
                D lo[3], hi[3];
                for (int c = 0; c < 3; c++) {
                    lo[c] = p[c] - p[3];
                    hi[c] = p[c] + p[3];
                }
                if (!touches(t, R, 0, lo, hi)) continue;
            }
            int k = meeting(i, N);
            /* the second time and later: only pairs with a new ball */
            for (int a = 0; a < k; a++)
                if (i >= from || N[a] >= from)
                    pair_on_facets(i, N[a], t, R, &H, &n, &room);
        }
        for (long i = 0; i < n; i++) {
            const D *p = H + 4 * i;
            int f = (int)p[3];
            /* still open? The ball in one corner often covers the others */
            while (cover(p, 1 - 1e-9, 1 - 1e-9, 0, 0) < 0) {
                /* a ball as in cvor_facets */
                D no[6];
                sheet_normal(f, p, no);
                memcpy(no + 3, Nf + 3 * f, 24);
                int pp[2] = {pat[f], pat[f]};
                Sig s = {2, 0, pp, no, 0, 0};
                D r = grade_cap(p, radius_at(p, &s));
                add++;
                if (vertex_ball(Fv + 3 * f, 3, .9)) continue;
                add_ball(p, r, 2, f);
                if (too_small(p, r, 1, f) || nb > maxb) {
                    add = -add;
                    goto done;
                }
            }
        }
    }
done:
    tree_free(&tn);
    free(Rn);
    free(H);
    free(N);
    return add;
}

/* ================================ Seeds ================================= */

static D *Sd_;       /* the seeds: x y z */
static int *St;      /* for each: its three balls, and 1 if its partner was
                        covered (a lone seed), else 0 */
static long nS, mS;  /* how many seeds; how many there is room for */
static long cnt[8];  /* counts, see cvor_triples */

/* three_balls: the two points where the spheres of balls a, b, c cross.
   Out: o  the two points, one after the other; they mirror each other
           across the plane of the centers
        returns 0 if the spheres do not cross, or the centers are (almost)
        on one line */
static int three_balls(const D *a, const D *b, const D *c, D *o) {
    D u[3], v[3]; /* from center a to b, and to c */
    for (int k = 0; k < 3; k++) {
        u[k] = b[k] - a[k];
        v[k] = c[k] - a[k];
    }
    D uu = DOT(u, u), vv = DOT(v, v), uv = DOT(u, v), de = uu * vv - uv * uv;
    if (de < 1e-10 * uu * vv) return 0; /* on one line */
    /* w: from a to the point of the centers' plane that is under both
       crossing points, w = s u + t v */
    D e = .5 * (a[3] * a[3] - b[3] * b[3] + uu),
      f = .5 * (a[3] * a[3] - c[3] * c[3] + vv);
    D s = (e * vv - f * uv) / de, t = (f * uu - e * uv) / de;
    D w[3];
    for (int k = 0; k < 3; k++) w[k] = s * u[k] + t * v[k];
    D h = a[3] * a[3] - DOT(w, w); /* their height over the plane, squared */
    if (h <= 0) return 0;
    /* go that far to both sides, along the plane's normal n */
    D n[3] = {u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2],
              u[0] * v[1] - u[1] * v[0]};
    D q = sqrt(h / DOT(n, n));
    for (int k = 0; k < 3; k++) {
        o[k] = a[k] + w[k] + q * n[k];
        o[3 + k] = a[k] + w[k] - q * n[k];
    }
    return 1;
}

/* two_disks: 2D: the two points where the circles of disks a, b cross.
   Out: o  the two points; they mirror each other across the line of centers
        returns 0 if the circles do not cross */
static int two_disks(const D *a, const D *b, D *o) {
    D x = b[0] - a[0], y = b[1] - a[1], l = x * x + y * y;
    /* t: how far along the way from a to b, as a share of it, the two
       points are; h: how far to its sides */
    D t = .5 * (a[3] * a[3] - b[3] * b[3] + l) / l;
    D h = a[3] * a[3] / l - t * t;
    if (h <= 0) return 0;
    h = sqrt(h);
    o[0] = a[0] + t * x - h * y;
    o[1] = a[1] + t * y + h * x;
    o[3] = a[0] + t * x + h * y;
    o[4] = a[1] + t * y - h * x;
    o[2] = o[5] = a[2];
    return 1;
}

/* cvor_triples: make the seeds from all triples of balls that meet, and find
   the balls to shrink.
   (2D: from all pairs of disks that meet; it says "triple" below all the
   same.) Of a triple's two points:
   - neither inside another ball: both are seeds;
   - both inside other balls: no seeds;
   - one inside, by less than htol x radius: a near-tie of four balls that
     curved surfaces give; the other one is a seed, alone;
   - one inside, by more: the ball around it should shrink until the point
     is free. On flat facets this does not happen.
   Of the seed pairs that are left, the point midway between the two is on
   the Voronoi face. If it is farther from the surface than etol x the
   feature size there (the smallest radius of the three / frac), the balls
   are too large for the shape: the largest one shrinks by a quarter.
   In:  etol    see above; 0: no such check
        shrink  1: shrink those balls, and leave those triples out (call
                cvor_lines and cvor_facets next, to fill the gaps this opens).
                No ball shrinks below rmin: there a detail of the surface is
                smaller than the cells may be, and to shrink some balls only
                would make more and more of them, for nothing
                0: change no ball, and keep the lone seeds
        keep    never shrink a ball below keep x its first radius
        htol    see above
   Out: out[0]  triples whose spheres cross
        out[1]  both points covered
        out[2]  one covered, deeper than htol
        out[3]  those of out[2] that keep did not allow to be freed
        out[4]  how many balls were shrunk
        out[5]  near-ties
        out[6]  pairs that miss the surface by more than etol
        returns how many seeds; get them with cvor_seeds */
long cvor_triples(int shrink, D keep, D htol, D etol, long *out) {
    int *N = grab(4L * nb + 4); /* the balls that meet ball i */
    D *nr = grab(8L * nb);      /* each ball's new radius */
    const D tol = 1 - 1e-7;       /* a point on a sphere is not inside */
    nS = 0;
    memset(cnt, 0, sizeof cnt);
    for (int i = 0; i < nb; i++) nr[i] = B[4 * i + 3];
    for (int i = 0; i < nb; i++) {
        if (i % 256 == 0) cvor_tell(i, nb, nS);
        const D *p = B + 4 * i;
        /* in its own and larger classes only: each triple is then found
           once, from its smallest ball */
        int n = meeting(i, N);
        /* every two of them that also meet each other */
        for (int a = 0; a < n; a++)
        for (int b = flat ? a : a + 1; b < (flat ? a + 1 : n); b++) {
            int j = N[a], k = flat ? i : N[b];
            D o[6];
            if (flat) {
                if (!two_disks(p, B + 4 * j, o)) continue;
            } else {
                if (dist(B + 4 * j, B + 4 * k) >= B[4 * j + 3] + B[4 * k + 3])
                    continue;
                if (!three_balls(p, B + 4 * j, B + 4 * k, o)) continue;
            }
            cnt[0]++;
            /* c1, c2: a ball that covers the first, second point, or -1 */
            int x[3] = {i, j, k};
            int c1 = cover(o, tol, tol, x, 3),
                c2 = cover(o + 3, tol, tol, x, 3);
            if (c1 >= 0 && c2 >= 0) {
                cnt[1]++;
                continue;
            }
            int lone = c1 >= 0 || c2 >= 0;
            if (lone) {
                int q = c1 >= 0 ? c1 : c2;
                /* d: the radius at which ball q just frees the point */
                D d = dist(c1 >= 0 ? o : o + 3, B + 4 * q) * (1 - 1e-6);
                if (d > (1 - htol) * B[4 * q + 3])
                    cnt[5]++; /* a near-tie */
                else {
                    cnt[2]++;
                    if (d >= keep * R0[q] && d >= rmin)
                        nr[q] = fmin(nr[q], d);
                    else
                        cnt[3]++;
                    if (shrink) continue;
                }
            }
            if (etol > 0 && !lone) {
                D m[3], rs = fmin(p[3], fmin(B[4 * j + 3], B[4 * k + 3]));
                D lim = etol * rs / frac;
                Sig none = {0, 0, 0, 0, 0, 0};
                /* the face between the two seeds is the triangle of the
                   three ball centers (each center is as far from one seed as
                   from the other). Its middle, and the points halfway along
                   its sides and halfway to them, are tested: over a gentle
                   fold the sides are the worst place. (2D: the face is
                   between the two centers) */
                const D *v[3] = {p, B + 4 * j, B + 4 * k};
                static const D bary[7][3] = {
                    {1 / 3., 1 / 3., 1 / 3.}, {.5, .5, 0}, {0, .5, .5},
                    {.5, 0, .5}, {.25, .25, .5}, {.5, .25, .25},
                    {.25, .5, .25}};
                int far_ = 0;
                for (int t = 0; t < 7 && !far_; t++) {
                    for (int y = 0; y < 3; y++)
                        m[y] = bary[t][0] * v[0][y] + bary[t][1] * v[1][y] +
                               bary[t][2] * v[2][y];
                    D d = lim;
                    nearest_other(flat ? &ts : &tf, 0, m, &none, flat, &d);
                    far_ = d >= lim; /* no facet as near as lim */
                }
                if (far_) {
                    cnt[6]++;
                    int q = i;
                    if (B[4 * j + 3] > B[4 * q + 3]) q = j;
                    if (B[4 * k + 3] > B[4 * q + 3]) q = k;
                    D n2 = .75 * B[4 * q + 3];
                    if (shrink && n2 >= .1 * R0[q] && n2 >= rmin) {
                        nr[q] = fmin(nr[q], n2);
                        if (!bf[q]) nflag++;
                        bf[q] = 1;
                    }
                }
            }
            /* store the points that are not covered */
            if (nS + 2 > mS) {
                mS = mS ? 2 * mS : 65536;
                Sd_ = more(Sd_, 24L * mS);
                St = more(St, 16L * mS);
            }
            for (int y = 0; y < 2; y++) {
                if ((y ? c2 : c1) >= 0) continue;
                memcpy(Sd_ + 3 * nS, o + 3 * y, 24);
                St[4 * nS] = i;
                St[4 * nS + 1] = j;
                St[4 * nS + 2] = k;
                St[4 * nS + 3] = lone;
                nS++;
            }
        }
    }
    /* shrink. A ball stays in its class's grid: the class is only an upper
       limit for the radius */
    long ch = 0;
    if (shrink) {
        for (int i = 0; i < nb; i++) ch += nr[i] < B[4 * i + 3];
        /* keep the old extents, for cvor_facets */
        tree_free(&tR);
        Rb = more(Rb, 48L * ch + 8);
        D *lo = grab(24L * ch + 8), *hi = grab(24L * ch + 8);
        nR = 0;
        for (int i = 0; i < nb; i++)
            if (nr[i] < B[4 * i + 3]) {
                for (int c = 0; c < 3; c++) {
                    Rb[6 * nR + c] = lo[3 * nR + c] =
                        B[4 * i + c] - B[4 * i + 3];
                    Rb[6 * nR + 3 + c] = hi[3 * nR + c] =
                        B[4 * i + c] + B[4 * i + 3];
                }
                nR++;
                B[4 * i + 3] = nr[i];
            }
        tree_make(&tR, lo, hi, nR, 0);
        free(lo);
        free(hi);
    }
    free(N);
    free(nr);
    memcpy(out, cnt, sizeof cnt);
    out[4] = ch;
    return nS;
}

/* cvor_nball: how many balls there are. */
long cvor_nball(void) { return nb; }

/* cvor_getballs: copy the balls out.
   Out: o  4 per ball: x y z radius; k  its kind; s  what it came from */
void cvor_getballs(D *o, int *k, int *s) {
    memcpy(o, B, 32L * nb);
    memcpy(k, bk, 4L * nb);
    memcpy(s, bsrc, 4L * nb);
}

/* ================ What a surface needs (compute / plc_check) ============= */

/* For cvor_places: a ball and the number of the box of space it is in. */
typedef struct { uint64_t box; int ball; } Boxed;
static int by_box(const void *a, const void *b) {
    const Boxed *x = a, *y = b;
    if (x->box != y->box) return x->box < y->box ? -1 : 1;
    return x->ball - y->ball;
}

/* cvor_places: where many of the balls are close together.
   Space is cut into boxes w wide. The box with the most balls gives a place:
   the middle of its balls, and all the balls not farther than w from that.
   Then the same again with the balls that are left.
   In:  w     how large a place is
        least a place has at least so many balls
        most  not more places than this
   Out: x     3 per place: its middle
        n     1 per place: how many balls
        returns how many places */
int cvor_places(D w, long least, int most, D *x, int *n) {
    /* a place can lie across boxes, and its fullest box has less than least:
       so look at a few more boxes than there are places to find */
    static const int tries = 4;
    Boxed *a = grab(16L * nb + 16);
    char *gone = grab(nb + 1L);
    int np = 0;
    memset(gone, 0, nb + 1L);
    for (int t = 0; t < tries * most && np < most; t++) {
        long m = 0;
        for (int i = 0; i < nb; i++) {
            const D *p = B + 4 * i;
            if (gone[i]) continue;
            a[m].box = cell_key(0, floor(p[0] / w), floor(p[1] / w),
                                floor(p[2] / w));
            a[m++].ball = i;
        }
        if (m < least) break;
        qsort(a, m, sizeof *a, by_box);
        /* the longest run of one box: balls a[at] to a[at + len - 1] */
        long at = 0, len = 0;
        for (long i = 0, j; i < m; i = j) {
            for (j = i; j < m && a[j].box == a[i].box; j++);
            if (j - i > len) len = j - i, at = i;
        }
        D c[3] = {0, 0, 0};
        for (long i = at; i < at + len; i++)
            for (int y = 0; y < 3; y++) c[y] += B[4 * a[i].ball + y] / len;
        long k = 0;
        for (int i = 0; i < nb; i++) {
            if (gone[i] || dist(B + 4 * i, c) > w) continue;
            gone[i] = 1;
            k++;
        }
        for (long i = at; i < at + len; i++) gone[a[i].ball] = 1;
        if (k < least) continue;
        memcpy(x + 3 * np, c, 24);
        n[np++] = (int)k;
    }
    free(a);
    free(gone);
    return np;
}

/* cvor_facet_sizes: how small the balls are on each facet.
   Out: r  per facet: the smallest radius of the balls whose center is on it
           (also on its edges and vertices); without one, the radius of a ball
           that covers its middle */
void cvor_facet_sizes(D *r) {
    for (int f = 0; f < nf; f++) r[f] = -1;
    for (int i = 0; i < nb; i++) {
        const D *p = B + 4 * i;
        D e = 1e-6 * p[3], lo[3], hi[3];
        for (int c = 0; c < 3; c++) {
            lo[c] = p[c] - e;
            hi[c] = p[c] + e;
        }
        nFb = 0;
        facets_in(0, lo, hi);
        for (long z = 0; z < nFb; z++) {
            int f = Fb[z];
            if (tri_dist(p, f) <= e && (r[f] < 0 || p[3] < r[f])) r[f] = p[3];
        }
        /* a facet ball's own facet, whatever the rounding */
        if (bk[i] == 2 && (r[bsrc[i]] < 0 || p[3] < r[bsrc[i]]))
            r[bsrc[i]] = p[3];
    }
    for (int f = 0; f < nf; f++) {
        if (r[f] >= 0) continue;
        const D *t = T + 9 * f;
        D m[3];
        for (int c = 0; c < 3; c++) m[c] = (t[c] + t[3 + c] + t[6 + c]) / 3;
        int q = cover(m, 1, 1, 0, 0);
        r[f] = q >= 0 ? B[4 * q + 3] : h_at(m);
    }
}

/* For cvor_why: facet ball i, its facet and what limits its radius (see
   limit), as one number. */
typedef struct { uint64_t pair; int ball; } Limited;
static int by_pair(const void *a, const void *b) {
    const Limited *x = a, *y = b;
    if (x->pair != y->pair) return x->pair < y->pair ? -1 : 1;
    return x->ball - y->ball;
}

/* what_limits: radius_at again for facet ball i: sets limit and apart. */
static void what_limits(int i) {
    int f = bsrc[i], pp[2] = {pat[f], pat[f]};
    D no[6];
    sheet_normal(f, B + 4 * i, no);
    memcpy(no + 3, Nf + 3 * f, 24);
    Sig s = {2, 0, pp, no, 0, 0};
    radius_at(B + 4 * i, &s);
}

/* cvor_why: why are the balls small around x? Each facet ball there is on one
   facet and too near to another one, or to a segment. The pair that most of
   the balls have goes to small, for cvor_small, with its smallest ball. If
   there is no such pair small.w[2] is 0.
   In: x, w  a place of cvor_places: its middle, how large it is */
void cvor_why(const D *x, D w) {
    /* enough balls for a vote; with more than these, every kth one */
    static const long enough = 1000;
    long n = 0, k = 0, m = 0;
    Limited *a = grab(16L * 2 * enough + 16);
    small.w[0] = 1;
    small.w[1] = small.w[2] = small.w[3] = 0;
    for (int i = 0; i < nb; i++)
        n += bk[i] == 2 && dist(B + 4 * i, x) <= w;
    long step = n / enough + 1;
    for (int i = 0; i < nb; i++) {
        if (bk[i] != 2 || dist(B + 4 * i, x) > w || k++ % step) continue;
        what_limits(i);
        if (limit == -1) continue; /* nothing is near: h is the limit */
        uint64_t f = bsrc[i], g = limit < 0 ? (uint64_t)nf - limit : limit;
        a[m].pair = f < g ? f << 32 | g : g << 32 | f;
        a[m++].ball = i;
    }
    qsort(a, m, sizeof *a, by_pair);
    long at = 0, len = 0;
    for (long i = 0, j; i < m; i = j) {
        for (j = i; j < m && a[j].pair == a[i].pair; j++);
        if (j - i > len) len = j - i, at = i;
    }
    if (len) {
        long s = at;
        for (long i = at; i < at + len; i++)
            if (B[4 * a[i].ball + 3] < B[4 * a[s].ball + 3]) s = i;
        int i = a[s].ball;
        what_limits(i);
        memcpy(small.p, B + 4 * i, 24);
        small.r = B[4 * i + 3];
        small.d = apart;
        small.w[1] = bsrc[i];
        small.w[2] = limit < 0 ? 2 : 1;
        small.w[3] = limit < 0 ? -2 - limit : limit;
    }
    free(a);
}

/* cvor_seeds: copy the last cvor_triples' seeds out.
   Out: o  3 per seed: x y z; t  4 per seed: its three balls, 1 if alone */
void cvor_seeds(D *o, int *t) {
    memcpy(o, Sd_, 24L * nS);
    memcpy(t, St, 16L * nS);
}

static int *nl_;     /* the points that points_near found ... */
static int nn_, mn_; /* ... how many; how many there is room for */

/* points_near: the points of tree t (over the coordinates P, 3 each) that
   are not farther than r from p, below node k, added to nl_. */
static void points_near(const Tree *t, const D *P, int k, const D *p, D r) {
    const Node *q = t->nd + k;
    if (box_dist(q, p) > r) return;
    if (q->a >= 0) {
        points_near(t, P, q->a, p, r);
        points_near(t, P, q->b, p, r);
        return;
    }
    for (int i = q->s; i < q->s + q->n; i++) {
        int e = t->id[i];
        if (dist(p, P + 3 * e) > r) continue;
        if (nn_ == mn_) {
            mn_ = mn_ ? 2 * mn_ : 256;
            nl_ = more(nl_, 4L * mn_);
        }
        nl_[nn_++] = e;
    }
}

/* cvor_thin: which seeds to keep, of those that almost coincide.
   Where four balls nearly meet at one point, their triples give two or more
   pairs almost on top of each other, and badly shaped cells. One pair is
   enough. Both seeds of a pair go together, so what is left is still a
   mirror image across a flat surface; the seeds that stay do not move, so
   they are still on their balls.
   In:  m     the material of each seed of the last cvor_triples
        tol   two pairs are close if each seed of one is nearer to one of the
              other than tol x the smallest of the pair's three radii
   Out: keep  1 or 0 for each seed
        out   [0] how many were duplicates (closer than 1e-3 of a radius),
              [1] how many more were close */
void cvor_thin(const int *m, D tol, int *keep, long *out) {
    int n = (int)nS;
    Tree t;
    out[0] = out[1] = 0;
    if (!n) return;
    /* 1. duplicates: of two in one material, the later one goes */
    char *gone = grab(n);
    memset(gone, 0, n);
    tree_make(&t, Sd_, Sd_, n, 0);
    for (int i = 0; i < n; i++) {
        D r = 1e-3 * B[4 * St[4 * i] + 3];
        nn_ = 0;
        points_near(&t, Sd_, 0, Sd_ + 3 * i, r);
        for (int k = 0; k < nn_; k++) {
            int j = nl_[k];
            if (j < i && m[i] == m[j] &&
                dist(Sd_ + 3 * i, Sd_ + 3 * j) <
                    fmin(r, 1e-3 * B[4 * St[4 * j] + 3]))
                gone[i] = 1;
        }
        keep[i] = 0;
    }
    /* 2. the pairs (or single seeds) that are left: unit u is seeds
       first[u] and last[u]; those with corner and line balls come first,
       and stay. rank: the sum of its balls' kinds, 0 to 6 */
    int *first = grab(4L * n), *last = grab(4L * n), nu = 0, before = -1;
    for (int i = 0; i < n; i++) {
        out[0] += gone[i];
        if (gone[i]) continue;
        if (before >= 0 && !memcmp(St + 4 * i, St + 4 * before, 12))
            last[nu - 1] = i;
        else {
            first[nu] = last[nu] = i;
            nu++;
        }
        before = i;
    }
    for (int rank = 0; rank <= 6; rank++)
        for (int u = 0; u < nu; u++) {
            const int *b = St + 4 * first[u];
            if (bk[b[0]] + bk[b[1]] + bk[b[2]] != rank) continue;
            D r = tol * fmin(B[4 * b[0] + 3],
                             fmin(B[4 * b[1] + 3], B[4 * b[2] + 3]));
            /* it goes if every seed of it has a kept seed close by, in the
               same material */
            int all = 1;
            for (int i = first[u]; i <= last[u] && all; i++) {
                if (gone[i]) continue;
                int one = 0;
                nn_ = 0;
                points_near(&t, Sd_, 0, Sd_ + 3 * i, r);
                for (int k = 0; k < nn_ && !one; k++)
                    one = keep[nl_[k]] && m[nl_[k]] == m[i];
                all = one;
            }
            if (!all)
                for (int i = first[u]; i <= last[u]; i++) keep[i] = !gone[i];
        }
    /* 3. A seed that has a kept neighbor this close while its partner has
       none (curved surfaces only): drop it alone. Its neighbor does its
       work, and the partner stays. This moves the face a little, so the two
       must be closer than above: 3 times; at corners and lines, where the
       seeds of several sheets should stay at equal distances, 20 times. */
    for (int i = 0; i < n; i++) {
        if (!keep[i]) continue;
        const int *b = St + 4 * i;
        D r = tol * fmin(B[4 * b[0] + 3],
                         fmin(B[4 * b[1] + 3], B[4 * b[2] + 3]));
        r /= bk[b[0]] == 2 && bk[b[1]] == 2 && bk[b[2]] == 2 ? 3 : 20;
        nn_ = 0;
        points_near(&t, Sd_, 0, Sd_ + 3 * i, r);
        for (int k = 0; k < nn_; k++) {
            int j = nl_[k];
            if (j < i && keep[j] && m[j] == m[i]) {
                keep[i] = 0;
                break;
            }
        }
    }
    for (int i = 0; i < n; i++) out[1] += !keep[i] && !gone[i];
    free(gone);
    free(first);
    free(last);
    tree_free(&t);
}

/* ============================ Interior fill =============================
   Seeds inside the materials, away from the surfaces. The spacing at p is
        min( hf x h(p),
             smallest over all balls of fs x radius + fg x distance )
   so it is as fine as the balls at a surface and coarser away from it. No
   fill seed is inside a ball: that would spoil the faces on the surface. */

static Tree tb;    /* a tree over the ball centers; weight: the radius */
static D fg, fs_;  /* fg and fs above */
static D hf;       /* h here is a ball's radius; hf turns it into a spacing */

/* size_search: lower *best to the smallest fs x radius + fg x distance of
   the balls below node k. */
static void size_search(int k, const D *p, D *best) {
    Node *q = tb.nd + k;
    if (fs_ * q->w + fg * box_dist(q, p) >= *best) return;
    if (q->a < 0) {
        for (int i = q->s; i < q->s + q->n; i++) {
            int e = tb.id[i];
            D v = fs_ * B[4 * e + 3] + fg * dist(p, B + 4 * e);
            if (v < *best) *best = v;
        }
        return;
    }
    /* the nearer child first */
    int a = q->a, b = q->b;
    if (box_dist(tb.nd + a, p) > box_dist(tb.nd + b, p)) {
        int t = a;
        a = b;
        b = t;
    }
    size_search(a, p, best);
    size_search(b, p, best);
}

/* fill_size: the fill's spacing at p. */
static D fill_size(const D *p) {
    D s = hf * h_at(p);
    size_search(0, p, &s);
    return s;
}

static D *Cq;        /* the candidates: x y z spacing */
static long nC, mC;  /* how many; how many there is room for */

/* octree: random candidates in the cube at lo, s wide. A cube wider than
   0.6 x the spacing at its middle is cut in 8, so there are enough
   candidates where the spacing is small and not too many elsewhere.
   In: nd  how many random points in each smallest cube; the ones inside a
           ball are left out */
static void octree(const D *lo, D s, int nd) {
    D c[3] = {lo[0] + s / 2, lo[1] + s / 2, lo[2] + s / 2};
    D z = fill_size(c);
    if (s > .6 * z) {
        for (int a = 0; a < 8; a++) {
            D l[3] = {lo[0] + (a & 1) * s / 2, lo[1] + (a >> 1 & 1) * s / 2,
                      lo[2] + (a >> 2) * s / 2};
            octree(l, s / 2, nd);
        }
        return;
    }
    for (int i = 0; i < nd; i++) {
        D p[3];
        for (int k = 0; k < 3; k++) p[k] = lo[k] + rnd() * s;
        if (cover(p, 1.0, 1.0, 0, 0) >= 0) continue;
        if (nC == mC) {
            mC = mC ? 2 * mC : 65536;
            Cq = more(Cq, 32L * mC);
        }
        memcpy(Cq + 4 * nC, p, 24);
        Cq[4 * nC + 3] = fill_size(p);
        nC++;
    }
}

/* quadtree: the same in 2D, in the plane z = lo[2]. */
static void quadtree(const D *lo, D s, int nd) {
    D c[3] = {lo[0] + s / 2, lo[1] + s / 2, lo[2]};
    if (s > .6 * fill_size(c)) {
        for (int a = 0; a < 4; a++) {
            D l[3] = {lo[0] + (a & 1) * s / 2, lo[1] + (a >> 1) * s / 2,
                      lo[2]};
            quadtree(l, s / 2, nd);
        }
        return;
    }
    for (int i = 0; i < nd; i++) {
        D p[3] = {lo[0] + rnd() * s, 0, lo[2]};
        p[1] = lo[1] + rnd() * s;
        if (cover(p, 1.0, 1.0, 0, 0) >= 0) continue;
        if (nC == mC) {
            mC = mC ? 2 * mC : 65536;
            Cq = more(Cq, 32L * mC);
        }
        memcpy(Cq + 4 * nC, p, 24);
        Cq[4 * nC + 3] = fill_size(p);
        nC++;
    }
}

/* cvor_cand: the fill's candidates, in random order.
   In:  lo, hi  the model's box
        fs, g   fs and fg of the spacing above
        hf_     hf of the spacing above
        nd      random points per smallest cube
   Out: returns how many; get them with cvor_getcand. The caller drops
        those outside the materials, and cvor_poisson picks from the rest */
long cvor_cand(const D *lo, const D *hi, D fs, D g, D hf_, int nd) {
    hf = hf_;
    fs_ = fs;
    fg = g;
    /* the tree over the ball centers */
    D *w = grab(8L * nb), *c = grab(24L * nb);
    for (int i = 0; i < nb; i++) {
        w[i] = B[4 * i + 3];
        memcpy(c + 3 * i, B + 4 * i, 24);
    }
    tree_free(&tb);
    tree_make(&tb, c, c, nb, w);
    free(w);
    free(c);
    /* cubes 2 x the largest h wide over the box, each cut up as needed */
    nC = 0;
    D x = 2 * H0;
    int n[3];
    for (int k = 0; k < 3; k++) n[k] = (int)ceil((hi[k] - lo[k]) / x);
    if (flat) n[2] = 1;
    for (int i = 0; i < n[0]; i++)
    for (int j = 0; j < n[1]; j++)
    for (int k = 0; k < n[2]; k++) {
        cvor_tell(((long)i * n[1] + j) * n[2] + k, (long)n[0] * n[1] * n[2],
                  nC);
        D l[3] = {lo[0] + i * x, lo[1] + j * x, lo[2] + k * x};
        if (flat)
            quadtree(l, x, nd);
        else
            octree(l, x, nd);
    }
    /* random order */
    for (long i = nC - 1; i > 0; i--) {
        long j = (long)(rnd() * (i + 1));
        D t[4];
        memcpy(t, Cq + 4 * i, 32);
        memcpy(Cq + 4 * i, Cq + 4 * j, 32);
        memcpy(Cq + 4 * j, t, 32);
    }
    return nC;
}

/* cvor_getcand: copy the candidates out. Out: o  4 each: x y z spacing */
void cvor_getcand(D *o) { memcpy(o, Cq, 32L * nC); }

/* cvor_poisson: pick the fill seeds: go through the candidates in order and
   keep each one that has no kept point nearer than its own spacing (a
   Poisson disk sample with a varying distance).
   In:  nfix, X  the surface seeds, 3 each: always kept
        n, C     the candidates, 4 each: x y z spacing
        ff       the distance to a surface seed only has to be ff x spacing
   Out: keep     1 or 0 for each candidate
        returns how many were kept
   The kept points are in hash grids by size class, as the balls are. Classes
   much finer than the candidate's spacing (cells under a quarter of it) are
   not searched, to save time: the spacing changes gradually, so points that
   fine are not expected so near. */
long cvor_poisson(long nfix, const D *X, long n, const D *C, D ff, char *keep) {
    /* sm: the smallest spacing, class 0's cell; L0: the largest class */
    D sm = 1e300, top = 0;
    for (long i = 0; i < n; i++) sm = fmin(sm, C[4 * i + 3]);
    for (long i = 0; i < n; i++) top = fmax(top, C[4 * i + 3]);
    int L0 = 0;
    while (ldexp(sm, L0) < top) L0++;
    /* h: the hash table, M entries; nx: next in the chain; lv: class;
       Q: the kept points, m of them, surface seeds first */
    long M = 1;
    while (M < 2 * (nfix + n) + 16) M *= 2;
    int *h = grab(4 * M), *nx = grab(4L * (nfix + n) + 4),
        *lv = grab(4L * (nfix + n) + 4);
    memset(h, 255, 4 * M);
    D *Q = grab(32L * (nfix + n) + 32);
    long m = 0, kept = 0;
    for (long i = 0; i < nfix + n; i++) {
        if (i % 1024 == 0) cvor_tell(i, nfix + n, kept);
        int fx = i < nfix; /* a surface seed? */
        D p[4];
        if (fx) {
            memcpy(p, X + 3 * i, 24);
            p[3] = fill_size(p);
        } else
            memcpy(p, C + 4 * (i - nfix), 32);
        /* bad: a kept point is too near */
        int bad = 0;
        if (!fx)
            /* large cells first: few to look at, and the kept point that is
               in the way is most often in one of them */
            for (int l = L0; l >= 0 && !bad; l--) {
                D c = ldexp(sm, l), rr = p[3];
                if (c < .25 * rr) break;
                long lo[3], hi[3];
                for (int y = 0; y < 3; y++) {
                    lo[y] = floor((p[y] - rr) / c);
                    hi[y] = floor((p[y] + rr) / c);
                }
                for (long a = lo[0]; a <= hi[0] && !bad; a++)
                for (long b = lo[1]; b <= hi[1] && !bad; b++)
                for (long d = lo[2]; d <= hi[2] && !bad; d++)
                    for (int q = h[cell_key(l, a, b, d) & (M - 1)]; q >= 0;
                         q = nx[q])
                        if (lv[q] == l && dist(p, Q + 4 * q) <
                                              (q < nfix ? ff : 1) * p[3]) {
                            bad = 1;
                            break;
                        }
            }
        if (bad) {
            keep[i - nfix] = 0;
            continue;
        }
        if (!fx) {
            keep[i - nfix] = 1;
            kept++;
        }
        /* put it in its class's grid */
        int l = 0;
        while (l < L0 && ldexp(sm, l) < p[3]) l++;
        memcpy(Q + 4 * m, p, 32);
        lv[m] = l;
        D c = ldexp(sm, l);
        uint64_t k = cell_key(l, floor(p[0] / c), floor(p[1] / c),
                              floor(p[2] / c)) & (M - 1);
        nx[m] = h[k];
        h[k] = m;
        m++;
    }
    free(h);
    free(nx);
    free(lv);
    free(Q);
    return kept;
}

/* cvor_free: give all memory back. */
void cvor_free(void) {
    free_geom();
    free(B); free(R0); free(bk); free(bf); free(bn); free(blv); free(bsrc);
    free(hh); free(Rb); free(Sd_); free(St); free(nl_); free(Cq); free(Fb);
    B = R0 = Rb = Sd_ = Cq = 0;
    bk = bf = bn = blv = bsrc = hh = St = nl_ = Fb = 0;
    nb = mb = nn_ = mn_ = 0;
    nS = mS = nC = mC = hm = 0;
    nFb = mFb = 0;
    tree_free(&tR);
    tree_free(&tb);
}
