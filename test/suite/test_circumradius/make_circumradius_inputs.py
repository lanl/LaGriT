#!/usr/bin/env python3
"""make_circumradius_inputs.py WORKDIR

Writes the meshes of test_circumradius (Python 3, standard library only).
Every cell has its own vertices. Coordinates are written with 17 digits,
so LaGriT reads exactly the numbers that the checker reads.
"""
import math
import os
import random
import sys


def write(path, cells):
    """ cells: (type, points); AVS UCD """
    points = [p for _, ps in cells for p in ps]
    with open(path, "w") as fp:
        fp.write("%d %d 0 0 0\n" % (len(points), len(cells)))
        for i, p in enumerate(points):
            fp.write("%d %.17g %.17g %.17g\n" % ((i + 1,) + tuple(p)))
        first = 1
        for i, (kind, ps) in enumerate(cells):
            fp.write("%d 1 %s %s\n" % (
                i + 1, kind, " ".join(str(first + k) for k in range(len(ps)))))
            first += len(ps)


def scaled(points, f):
    return [tuple(f * x for x in p) for p in points]


def main(work):
    rng = random.Random(412)

    def rand(n, size=1.0, at=(0.0, 0.0, 0.0)):
        return [tuple(at[k] + size * rng.random() for k in range(3)) for _ in range(n)]

    s3 = math.sqrt(3.0)
    equi = [(0, 0, 0), (1, 0, 0), (0.5, s3 / 2, 0)]
    right = [(0, 0, 0), (3, 0, 0), (0, 4, 0)]
    tris = [equi, right,
            [(0, 0, 0), (0, 0, 5), (0, 12, 0)],                    # right, in x = 0
            [(1, 1, 1), (2, 1, 1), (1.5, 1, 1.0001)],              # cap in y = 1
            [(0, 0, 0), (1, 0, 0), (0.5, 1e-6, 0)],                # flatter cap
            [(0, 0, 0), (1e-6, 0, 0), (0, 1, 1)],                  # needle
            scaled(right, 1e-25), scaled(right, 1e25),           # sizes
            [(0.25, 0.5, 1), (0.75, 0.5, 1), (0.25, 1, 1.5)],
            [(-1, 0, 0), (1, 0, 0), (0, 0, 1)]]
    tris += [rand(3) for _ in range(200)]
    write(os.path.join(work, "tri.inp"), [("tri", t) for t in tris])
    write(os.path.join(work, "tri_plain.inp"),
          [("tri", t) for t in (equi, right)] + [("tri", rand(3)) for _ in range(20)])

    corner = [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0, 0, 1)]
    regular = [(1, 1, 1), (1, -1, -1), (-1, 1, -1), (-1, -1, 1)]
    tets = [regular, corner,
            [(0, 0, 0), (0.01, 0, 0), (0, 0.01, 0), (0, 0, 1)],    # needle
            [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0.3, 0.3, 0.001)],  # cap
            [(0, 0, 0), (1, 0, 0), (1, 1, 0.01), (0, 1, 0)],       # slivers
            [(0, 0, 0), (1, 0, 0), (1.1, 1, 1e-4), (0, 1, 0)],
            [(0, 0, 0), (2, 0, 0), (1, 1, 1e-3), (1, -1, 1e-3)],
            [corner[0], corner[2], corner[1], corner[3]],          # inverted
            scaled(corner, 1e-25), scaled(corner, 1e25),
            [(0, 0, 0), (4, 0, 0), (0, 5, 0), (0, 0, 6)],
            [(0.5, 0.5, 0.5), (1.5, 0.5, 0.5), (0.5, 1.5, 0.5), (0.6, 0.6, 2.5)]]
    tets += [rand(4) for _ in range(200)]
    write(os.path.join(work, "tet.inp"), [("tet", t) for t in tets])

    utm = (500000.0, 4000000.0, 2000.0)
    write(os.path.join(work, "utm.inp"),
          [("tet", rand(4, 100.0, utm)) for _ in range(200)]
          + [("tri", rand(3, 100.0, utm)) for _ in range(200)])

    p = (0.1, 0.2, 0.3)
    flat = [("tri", equi), ("tet", corner),
            ("tri", [(0, 0, 0), (1, 1, 1), (3, 3, 3)]),            # on a line
            ("tri", [(0.1, 0.1, 0), (0.2, 0.2, 0), (0.7, 0.7, 0)]),
            ("tri", [p, p, (1, 0, 0)]), ("tri", [p, p, p]),        # same place
            ("tet", [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0)]),  # a square
            ("tet", [(0, 0, 0.1), (1, 0, 0.1), (0, 1, 0.1), (0.3, 0.3, 0.1)]),
            ("tet", [(0, 0, 0), (1, 1, 1), (2, 2, 2), (0, 1, 0)]),  # three on a line
            ("tet", [p, p, (1, 0, 0), (0, 1, 0)]), ("tet", [p, p, p, p]),
            ("tet", regular)]
    write(os.path.join(work, "flat.inp"), flat)

    cube = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0), (0, 0, 1), (1, 0, 1), (1, 1, 1), (0, 1, 1)]
    move = [(x + 2, y, z) for x, y, z in cube]
    write(os.path.join(work, "mixed.inp"),
          [("tri", right), ("line", [(0, 0, 5), (1, 0, 5)]), ("quad", cube[:4]),
           ("tet", corner), ("pyr", cube[:4] + [(0.5, 0.5, 1)]),
           ("prism", [cube[k] for k in (0, 1, 2, 4, 5, 6)]), ("hex", move)])

    # vertices in the unit cube, its corners, and vertices on its sides
    pts = [(float(x), float(y), float(z)) for x in (0, 1) for y in (0, 1) for z in (0, 1)]
    pts += rand(300)
    for k in range(3):                                         # on its sides
        for side in (0.0, 1.0):
            for _ in range(50):
                q = [rng.random(), rng.random()]
                q.insert(k, side)
                pts.append(tuple(q))
    with open(os.path.join(work, "points.inp"), "w") as fp:
        fp.write("%d 0 0 0 0\n" % len(pts))
        for i, q in enumerate(pts):
            fp.write("%d %.17g %.17g %.17g\n" % ((i + 1,) + q))


if __name__ == "__main__":
    main(sys.argv[1])
