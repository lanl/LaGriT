/*
 * lg_tri_cross.c -- do two triangles, or two segments, touch or cross
 * where they should not?
 *
 *   lg_tri_cross_   two triangles in space
 *   lg_seg_cross_   two segments in the plane
 *
 * In a good surface two triangles have only whole vertices or whole edges
 * in common. So vertices at the same coordinates are left out: the answer
 * is yes if the two have any other point in common. Touching counts: a
 * vertex on the inside of the other triangle, for example.
 *
 * Exact: only the signs of lg_orient3d and lg_orient2d decide
 * (lg_predicates3d.c, lg_predicates2d.c), so there is no tolerance.
 * A triangle of no area or a segment of no length has no side to be on:
 * the caller leaves those out.
 *
 * Called from Fortran (8-byte integers):
 *   call lg_tri_cross(a, b, iyes, p)   a(3,3), b(3,3): the vertices
 *   call lg_seg_cross(a, b, iyes)      a(2,2), b(2,2): the ends
 * iyes = 1 or 0. p(3): if 1, a point that they have in common (rounded).
 * Written for LaGriT, Dec 2026.
 */

#include <math.h>
#include <stdint.h>

void lg_orient3d_(const double *, const double *, const double *,
                  const double *, const double *, const double *,
                  const double *, const double *, const double *,
                  const double *, const double *, const double *, int64_t *);
void lg_orient2d_(const double *, const double *, const double *,
                  const double *, const double *, const double *, int64_t *);

/* or3: on which side of the plane a, b, c is d? 1, -1, or 0: on it */
static int or3(const double *a, const double *b, const double *c,
               const double *d)
{
    int64_t s;
    lg_orient3d_(a, a + 1, a + 2, b, b + 1, b + 2, c, c + 1, c + 2, d, d + 1,
                 d + 2, &s);
    return (int) s;
}

/* or2: on which side of the line a, b is c? For points in space: i and j
   are the two coordinates to use. */
static int or2(const double *a, const double *b, const double *c, int i,
               int j)
{
    int64_t s;
    lg_orient2d_(a + i, a + j, b + i, b + j, c + i, c + j, &s);
    return (int) s;
}

/* seg_seg: do the segments p-q and a-b have a point in common, in the plane
   of the coordinates i and j? */
static int seg_seg(const double *p, const double *q, const double *a,
                   const double *b, int i, int j)
{
    int s1 = or2(a, b, p, i, j), s2 = or2(a, b, q, i, j);
    int s3 = or2(p, q, a, i, j), s4 = or2(p, q, b, i, j);
    if (s1 * s2 > 0 || s3 * s4 > 0) return 0;
    if (s1 || s2 || s3 || s4) return 1;
    /* all on one line: do they overlap? */
    for (int k = i;; k = j) {
        if (fmax(p[k], q[k]) < fmin(a[k], b[k]) ||
            fmax(a[k], b[k]) < fmin(p[k], q[k]))
            return 0;
        if (k == j) return 1;
    }
}

/* axes: the two coordinates in which the triangle t looks largest */
static void axes(const double *t, int *i, int *j)
{
    double u[3], v[3], n[3];
    for (int k = 0; k < 3; k++) {
        u[k] = t[3 + k] - t[k];
        v[k] = t[6 + k] - t[k];
    }
    n[0] = fabs(u[1] * v[2] - u[2] * v[1]);
    n[1] = fabs(u[2] * v[0] - u[0] * v[2]);
    n[2] = fabs(u[0] * v[1] - u[1] * v[0]);
    *i = 1, *j = 2;
    if (n[1] > n[0]) *i = 0, *j = 2;
    if (n[2] > n[0] && n[2] > n[1]) *i = 0, *j = 1;
}

/* between: x = the point of the segment p-q where a quantity that is u at p
   and v at q is 0 (u and v are not of the same sign) */
static void between(const double *p, const double *q, double u, double v,
                    double *x)
{
    double t = u == v ? 0.5 : u / (u - v);
    t = t < 0 ? 0 : t > 1 ? 1 : t;
    for (int k = 0; k < 3; k++) x[k] = p[k] + t * (q[k] - p[k]);
}

/* height: how far p is from the plane a, b, c, times twice its area */
static double height(const double *a, const double *b, const double *c,
                     const double *p)
{
    double u[3], v[3], w[3];
    for (int k = 0; k < 3; k++) {
        u[k] = b[k] - a[k];
        v[k] = c[k] - a[k];
        w[k] = p[k] - a[k];
    }
    return w[0] * (u[1] * v[2] - u[2] * v[1]) +
           w[1] * (u[2] * v[0] - u[0] * v[2]) +
           w[2] * (u[0] * v[1] - u[1] * v[0]);
}

/* seg_tri: do the segment p-q and the triangle t have a point in common?
   x: such a point */
static int seg_tri(const double *p, const double *q, const double *t,
                   double *x)
{
    const double *a = t, *b = t + 3, *c = t + 6;
    int s1 = or3(a, b, c, p), s2 = or3(a, b, c, q);
    if (s1 * s2 > 0) return 0;
    if (s1 || s2) {
        /* the line p-q goes through the plane: inside the triangle? */
        int u = or3(p, q, a, b), v = or3(p, q, b, c), w = or3(p, q, c, a);
        between(p, q, s1 ? height(a, b, c, p) : 0.0,
                s2 ? height(a, b, c, q) : 0.0, x);
        return (u >= 0 && v >= 0 && w >= 0) || (u <= 0 && v <= 0 && w <= 0);
    }
    /* all in one plane: p is in the triangle, or p-q meets a side */
    int i, j;
    axes(t, &i, &j);
    int u = or2(a, b, p, i, j), v = or2(b, c, p, i, j),
        w = or2(c, a, p, i, j);
    if ((u >= 0 && v >= 0 && w >= 0) || (u <= 0 && v <= 0 && w <= 0)) {
        for (int k = 0; k < 3; k++) x[k] = p[k];
        return 1;
    }
    for (int k = 0; k < 3; k++) {
        const double *e = t + 3 * k, *f = t + 3 * ((k + 1) % 3);
        if (!seg_seg(p, q, e, f, i, j)) continue;
        double dx = f[i] - e[i], dy = f[j] - e[j];
        between(p, q, dx * (p[j] - e[j]) - dy * (p[i] - e[i]),
                dx * (q[j] - e[j]) - dy * (q[i] - e[i]), x);
        return 1;
    }
    return 0;
}

/* match: which of the n points a are also among the n points b (d numbers
   each)? Out: ia, ib  the places of the common ones first, then the others;
   returns how many are common */
static int match(const double *a, const double *b, int n, int d, int *ia,
                 int *ib)
{
    int m = 0, k = 0, used[3] = {0, 0, 0}, rest[3];
    for (int i = 0; i < n; i++) {
        int j = 0;
        for (; j < n; j++) {
            int same = !used[j];
            for (int c = 0; c < d && same; c++)
                same = a[d * i + c] == b[d * j + c];
            if (same) break;
        }
        if (j < n) {
            used[j] = 1;
            ia[m] = i;
            ib[m++] = j;
        } else
            rest[k++] = i;
    }
    for (int i = 0; i < k; i++) ia[m + i] = rest[i];
    for (int j = 0, i = m; j < n; j++)
        if (!used[j]) ib[i++] = j;
    return m;
}

void lg_tri_cross_(const double *a, const double *b, int64_t *iyes, double *x)
{
    int ia[3], ib[3], m = match(a, b, 3, 3, ia, ib);
    const double *p[3], *q[3];
    for (int k = 0; k < 3; k++) {
        p[k] = a + 3 * ia[k];
        q[k] = b + 3 * ib[k];
    }
    *iyes = 0;
    if (m == 0) {
        /* one of the sides of one must meet the other */
        for (int k = 0; k < 3 && !*iyes; k++)
            *iyes = seg_tri(a + 3 * k, a + 3 * ((k + 1) % 3), b, x) ||
                    seg_tri(b + 3 * k, b + 3 * ((k + 1) % 3), a, x);
    } else if (m == 1) {
        /* what they have in common reaches from the common vertex to the
           side across from it, of one or the other */
        *iyes = seg_tri(p[1], p[2], b, x) || seg_tri(q[1], q[2], a, x);
    } else if (m == 2) {
        /* only if one lies on the other: in one plane, on the same side of
           the common edge */
        if (or3(p[0], p[1], p[2], q[2]) == 0) {
            int i, j;
            axes(a, &i, &j);
            *iyes = or2(p[0], p[1], p[2], i, j) ==
                    or2(p[0], p[1], q[2], i, j);
            for (int k = 0; k < 3; k++) x[k] = 0.5 * (p[0][k] + p[1][k]);
        }
    }
    /* m = 3: the same triangle twice. Not asked here */
}

void lg_seg_cross_(const double *a, const double *b, int64_t *iyes)
{
    int ia[2], ib[2], m = match(a, b, 2, 2, ia, ib);
    *iyes = 0;
    if (m == 0) *iyes = seg_seg(a, a + 2, b, b + 2, 0, 1);
    if (m == 1) {
        /* only if they lie on each other: the same direction */
        const double *o = a + 2 * ia[0], *p = a + 2 * ia[1],
                     *q = b + 2 * ib[1];
        if (or2(o, p, q, 0, 1) == 0)
            *iyes = (p[0] - o[0]) * (q[0] - o[0]) +
                    (p[1] - o[1]) * (q[1] - o[1]) > 0;
    }
}
