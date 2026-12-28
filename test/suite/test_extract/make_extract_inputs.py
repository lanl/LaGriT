#!/usr/bin/env python3
"""make_extract_inputs.py WORKDIR

Writes the meshes of test_extract as AVS files (Python 3, standard
library only). All are the unit cube of 4 x 4 x 4 or 10 x 10 x 10 blocks,
material 1 below z = 1/2 and 2 above:

  hex      each block a hex          tet    6 tets in each block
  prism    2 prisms in each block    pyr    6 pyramids in each block, on
                                            a vertex in its middle
  mix      hexes, prisms, pyramids and tets side by side along x; every
           face between two cells is the same for both

  s_<type>.inp   4 blocks, straight
  j_<type>.inp   4 blocks, the inside vertices moved at random by up to a
                 fifth of a block: the faces of a block are not flat, and
                 a plane can go exactly through a few vertices only
  s_quad.inp, s_tri.inp   the unit square of 4 x 4 squares in the x-y
                 plane, material 1 below y = 1/2 and 2 above
  r_<type>.inp   10 blocks, with attributes at the vertices:
                 rad    distance from the middle of the cube
                 noise  random numbers from -1/2 to 1/2
                 near   integer: 1 if rad < 0.33, else 0
"""
import math
import os
import random
import sys

TYPES = ("hex", "tet", "prism", "pyr", "mix")


def grid(n, typ, jit=0.0):
    """V: vertices; C: (type, material, vertices from 1)"""
    rnd = random.Random(1)
    num = lambda i, j, k: 1 + i + (n + 1) * (j + (n + 1) * k)
    V = [[i / n, j / n, k / n] for k in range(n + 1) for j in range(n + 1) for i in range(n + 1)]
    for p in V:
        for c in range(3):
            if jit and 0 < p[c] < 1:
                p[c] += jit * (rnd.random() - 0.5) / n
    C = []
    for k in range(n):
        for j in range(n):
            for i in range(n):
                # q: the block, bottom 0 1 2 3, top 4 5 6 7, x to the right
                q = [num(i, j, k), num(i + 1, j, k), num(i + 1, j + 1, k), num(i, j + 1, k)]
                q += [v + (n + 1) ** 2 for v in q]
                m = 1 if 2 * k < n else 2
                kind = typ if typ != "mix" else TYPES_X[min(3, 4 * i // n)]
                if kind == "hex":
                    C.append(("hex", m, q[4:] + q[:4]))
                elif kind == "prism":
                    C += [("prism", m, [q[4 + a] for a in t] + [q[a] for a in t]) for t in ((0, 1, 2), (0, 2, 3))]
                elif kind == "tet":
                    C += [("tet", m, tet(V, [q[a] for a in t])) for t in
                          ((0, 1, 2, 6), (0, 2, 3, 6), (0, 3, 7, 6), (0, 7, 4, 6), (0, 4, 5, 6), (0, 5, 1, 6))]
                else:
                    V.append([sum(V[v - 1][c] for v in q) / 8 for c in range(3)])
                    top = len(V)
                    for f in ((0, 3, 2, 1), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)):
                        if typ == "mix" and f == (1, 2, 6, 5) and 4 * (i + 1) // n > 2:
                            # tets on the other side: two triangles, cut as they are
                            C += [("tet", m, tet(V, [top] + [q[a] for a in t])) for t in ((1, 2, 6), (1, 6, 5))]
                        else:
                            C.append(("pyr", m, [top] + [q[a] for a in reversed(f)]))
    return V, C


TYPES_X = ("hex", "prism", "pyr", "tet")


def tet(V, t):
    """a tet in the order of AVS files (LaGriT turns it around)"""
    a, b, c, d = [V[i - 1] for i in t]
    u, v, w = [[p[k] - a[k] for k in range(3)] for p in (b, c, d)]
    vol = (u[0] * (v[1] * w[2] - v[2] * w[1]) - u[1] * (v[0] * w[2] - v[2] * w[0]) + u[2] * (v[0] * w[1] - v[1] * w[0]))
    return t if vol < 0 else [t[0], t[2], t[1], t[3]]


def write(fn, V, C, F=()):
    """F: (name, kind, values at the vertices)"""
    with open(fn, "w") as f:
        f.write("%d %d %d 0 0\n" % (len(V), len(C), len(F)))
        f.writelines("%d %.17g %.17g %.17g\n" % ((i + 1,) + tuple(p)) for i, p in enumerate(V))
        f.writelines("%d %d %s %s\n" % (i + 1, m, t, " ".join(map(str, ids))) for i, (t, m, ids) in enumerate(C))
        if F:
            f.write("%d%s\n" % (len(F), " 1" * len(F)))
            f.writelines("%s, %s\n" % (n, k) for n, k, _ in F)
            f.writelines("%d %s\n" % (i + 1, " ".join("%.17g" % v[i] for _, _, v in F)) for i in range(len(V)))


def square(typ):
    """the unit square of quads or triangles"""
    V = [[i / 4, j / 4, 0.0] for j in range(5) for i in range(5)]
    C = []
    for j in range(4):
        for i in range(4):
            q = [1 + i + 5 * j, 2 + i + 5 * j, 7 + i + 5 * j, 6 + i + 5 * j]
            m = 1 if j < 2 else 2
            C += [("quad", m, q)] if typ == "quad" else [("tri", m, q[:3]), ("tri", m, [q[0], q[2], q[3]])]
    return V, C


def main(work):
    for t in ("quad", "tri"):
        write(os.path.join(work, "s_%s.inp" % t), *square(t))
    for t in TYPES:
        write(os.path.join(work, "s_%s.inp" % t), *grid(4, t))
        write(os.path.join(work, "j_%s.inp" % t), *grid(4, t, 0.4))
        V, C = grid(10, t)
        rad = [math.sqrt(sum((c - 0.5) ** 2 for c in p)) for p in V]
        rnd = random.Random(2)
        write(os.path.join(work, "r_%s.inp" % t), V, C, (
            ("rad", "real", rad), ("noise", "real", [rnd.random() - 0.5 for _ in V]),
            ("near", "integer", [int(r < 0.33) for r in rad])))


if __name__ == "__main__":
    main(sys.argv[1])
