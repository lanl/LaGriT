#!/usr/bin/env python3
"""make_connect_inputs.py

Writes the point files the test_connect_2d decks read: one set of 400
points in a 100 x 80 rectangle, placed at the origin and at offsets
(cd01-cd06), and harder sets in the xy plane (cd08-cd13): graded,
a 1000 x 1 grid, a grid with 1e-9 round-off, rings of cocircular
points, and a grid moved by multiples of 2**-40. The points come from a fixed linear congruential generator,
so the files are the same on every machine. Python 3, standard library.
"""
import sys

N = 400
LX, LY = 100.0, 80.0


def points():
    # Park-Miller minimal standard generator, fixed seed
    s = 20261102
    out = []
    for _ in range(N):
        s = (16807 * s) % 2147483647
        u = s / 2147483647.0
        s = (16807 * s) % 2147483647
        v = s / 2147483647.0
        out.append((u * LX, v * LY))
    return out


# name: (where the 2D coordinates go: x, y, z), offset (x, y, z)
SETS = {
    "cd01_origin":   ("xy", (0.0, 0.0, 0.0)),
    "cd02_utm":      ("xy", (4.0e5, 3.9e6, 0.0)),
    "cd03_negative": ("xy", (-6.5e5, -4.2e6, 0.0)),
    "cd04_y_only":   ("xy", (0.0, 3.9e6, 0.0)),
    "cd05_yz_plane": ("yz", (0.0, 2.0e5, 3.0e5)),
    "cd06_xz_plane": ("xz", (2.0e5, 0.0, 3.0e5)),
}


def write(name, plane, off, pts):
    with open(name + ".pts", "w") as f:
        f.write("%d 0 0 0 0\n" % len(pts))
        for i, (u, v) in enumerate(pts, 1):
            c = {"xy": (u, v, 0.0), "yz": (0.0, u, v), "xz": (u, 0.0, v)}[plane]
            x, y, z = (c[k] + off[k] for k in range(3))
            f.write("%d %.17g %.17g %.17g\n" % (i, x, y, z))


class Lcg:
    """Park-Miller minimal standard generator: u() in (0, 1)"""
    def __init__(self, seed):
        self.s = seed

    def u(self):
        self.s = (16807 * self.s) % 2147483647
        return self.s / 2147483647.0


def graded():
    """400 points crowded toward one corner: (u**3, v**3) * 100"""
    g = Lcg(7)
    return [(100.0 * g.u() ** 3, 100.0 * g.u() ** 3) for _ in range(N)]


def stretched():
    """a 31 x 31 grid 1000 long and 1 high"""
    return [(1000.0 * i / 30, 1.0 * j / 30) for i in range(31)
            for j in range(31)]


def jittered():
    """a 31 x 31 grid of the unit square, every point moved by up to
    1e-9: round-off in points meant to lie on the sides"""
    g = Lcg(11)
    return [(i / 30 + 1e-9 * (2 * g.u() - 1), j / 30 + 1e-9 * (2 * g.u() - 1))
            for i in range(31) for j in range(31)]


def rings():
    """a centre point and 10 rings of equally spaced points: many
    cocircular sets"""
    import math
    out = [(0.5, 0.5)]
    for k in range(1, 11):
        r = 0.05 * k
        n = int(2 * math.pi * r / 0.03)
        out += [(0.5 + r * math.cos(2 * math.pi * i / n),
                 0.5 + r * math.sin(2 * math.pi * i / n)) for i in range(n)]
    return out


def dyadic():
    """a 31 x 31 grid with spacing 1, every point moved by -1, 0 or 1
    times 2**-40: in-circle determinants far below what double-double
    can decide"""
    g = Lcg(13)
    def d():
        return (int(3 * g.u()) - 1) * 2.0 ** -40
    return [(i + d(), j + d()) for i in range(31) for j in range(31)]


def spike():
    """two lines that leave one point at 0.1 degrees, and pairs of points
    on both sides of each line, as createpts / conforming_voronoi makes
    them: closer together toward the tip. And 200 points in a box of
    40 x 40 around it"""
    import math
    g = Lcg(17)
    t = math.tan(math.radians(0.05))
    out = [(40.0 * g.u() - 20.0, 40.0 * g.u() - 20.0) for _ in range(200)]
    out = [p for p in out if abs(p[0]) > 0.2]
    s = 10.0
    while s > 0.02:
        w = s * t                       # half the width of the spike there
        for q in (-1.6 * w, -0.4 * w, 0.4 * w, 1.6 * w):
            out.append((q, s * (1.0 + 1e-5 * g.u())))
        s -= 2.0 * w
        if len(out) > 1500:
            s *= 0.8
    return out


def cluster():
    """300 points in a box of 100 x 100, and 300 more in a spot of 1e-6 x
    1e-6 in the middle of it"""
    g = Lcg(19)
    return [(100.0 * g.u(), 100.0 * g.u()) for _ in range(300)] + \
           [(50.0 + 1e-6 * g.u(), 50.0 + 1e-6 * g.u()) for _ in range(300)]


def wheel():
    """3000 points on a circle, nearly, and 40 close to its center, last:
    one of them replaces up to 3000 triangles at once"""
    import math
    g = Lcg(23)
    out = []
    for i in range(3000):
        a = 2 * math.pi * (i + 0.3 * g.u()) / 3000
        r = 10.0 + 1e-9 * g.u()
        out.append((r * math.cos(a), r * math.sin(a)))
    return out + [(0.1 * g.u(), 0.1 * g.u()) for _ in range(40)]


EXTRA = {"cd08_graded": graded, "cd09_stretched": stretched,
         "cd10_jitter": jittered, "cd11_rings": rings,
         "cd12_old_order": graded, "cd13_dyadic": dyadic,
         "cd14_materials": graded, "cd15_spike": spike,
         "cd16_spike_add": spike, "cd17_cluster": cluster,
         "cd18_wheel": wheel, "cd19_wheel_old": wheel}
# not in the xy plane
PLANE = {"cd17_cluster": ("xz", (0.0, 7.0, 0.0))}


def main():
    d = sys.argv[1] if len(sys.argv) > 1 else "."
    pts = points()
    for name, (plane, off) in SETS.items():
        write(d + "/" + name, plane, off, pts)
    for name, f in EXTRA.items():
        plane, off = PLANE.get(name, ("xy", (0.0, 0.0, 0.0)))
        write(d + "/" + name, plane, off, f())
    return 0


if __name__ == "__main__":
    sys.exit(main())
