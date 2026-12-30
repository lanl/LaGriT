/* cvor_octree.cpp: the size field of createpts / conforming_voronoi on
   LaGriT's own octree (poi_3D_octree.cpp, the one createpts / poisson_disk
   uses). The Voronoi sampler asks for h at millions of points; an hfield is
   evaluated once, at the octree's vertices, and looked up after that. One
   octree at a time.

   cvor_octree_build, cvor_octree_free: from createpts_cvor_lg.f90
   cvor_octree_h: from cvor_balls.c */
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <string>

#include "poi_3D_octree.h"

/* poi_3D_octree_lg.cpp: h of the hfield at n points (0 if all went well);
   poi_use_hfield says before that the name is an hfield's */
int hFromMlgi(std::size_t n, const double *x, const double *y, const double *z,
              double *h, bool variable, double h_spacing,
              const std::string &name);

static poi_octree::Octree *tree = nullptr; /* the octree in use, or none */

extern "C" {

/* createpts_cvor_lg.f90: shows that a long step goes on */
void cvor_tell(long done, long all, long n);

/* cvor_octree_free: remove the octree. */
void cvor_octree_free(void) {
    delete tree;
    tree = nullptr;
}

/* cvor_octree_build: put the hfield on an octree over a box.
   In:  box     xmin xmax ymin ymax zmin zmax
        floor   the hfield's smallest h: no leaf narrower than floor / 1.5.
                A leaf is not wider than the smallest h at its corners
        name    the hfield, ended by a 0
   Out: hmin, hmax  the range of h at the octree's vertices
        leaves      how many leaves
        why         what went wrong, ended by a 0; at most 80 characters
        returns 0, or 1 if it failed */
int cvor_octree_build(const double *box, double floor, const char *name,
                      double *hmin, double *hmax, long *leaves, char *why) {
    cvor_octree_free();
    poi_octree::Params p;
    for (int i = 0; i < 6; i++) p.box[i] = box[i];
    p.kfactor = 1.0;
    p.finest = floor / 1.5;
    p.rootsPerSide = 4; /* as poi_3D_octree_lg.cpp */
    p.batch = 8000000;
    const std::string field(name);
    tree = new poi_octree::Octree;
    std::string text, report;
    long points = 0; /* where the hfield was asked for h so far */
    int rc = tree->build(p, [&](std::size_t n, const double *x, const double *y,
                                const double *z, double *h) {
        int bad = hFromMlgi(n, x, y, z, h, true, floor, field);
        cvor_tell(0, 0, points += long(n));
        return bad;
    });
    if (rc != 0) text = tree->error();
    if (rc == 0 && tree->check(report) != 0) {
        rc = 1;
        text = "the octree fails its own check";
    }
    const std::size_t m = std::min<std::size_t>(text.size(), 79);
    text.copy(why, m);
    why[m] = 0;
    *leaves = 0;
    if (rc != 0) {
        cvor_octree_free();
        return 1;
    }
    *hmin = 1e300;
    *hmax = -1e300;
    for (std::size_t v = 0; v < tree->numVertices(); v++) {
        *hmin = std::min(*hmin, tree->vertexH(std::int32_t(v)));
        *hmax = std::max(*hmax, tree->vertexH(std::int32_t(v)));
    }
    *leaves = long(tree->stats().leaves);
    return 0;
}

/* cvor_octree_h: h at (x, y, z), interpolated in its leaf. */
double cvor_octree_h(double x, double y, double z) {
    return tree->lookupH(x, y, z);
}
}
