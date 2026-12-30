"""mesh_draw.py

Draws meshes in light and shadow as SVG: whole cells, seen from the left,
the front and above. Of two faces that overlap in the picture the one in
front hides the other, exactly. Used by make_addmesh_figures.py here and
by ../../demos/make_addmesh_demos.py. Python 3, standard library only.
"""
import math
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, "../../../../../test/suite/test_addmesh")
sys.path.insert(0, SUITE)
from check_addmesh import FACES, mean  # noqa: E402

YELLOW = "#ffe08a"
dot = lambda a, b: sum(x * y for x, y in zip(a, b))
sub = lambda a, b: tuple(x - y for x, y in zip(a, b))
cross = lambda a, b: (a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0])
unit = lambda a: tuple(x / math.sqrt(dot(a, a)) for x in a)
EYE = unit((-.3, -1, .35))   # from the picture to the eye
RIGHT = unit(cross((0, 0, 1), EYE))
UP = cross(EYE, RIGHT)
LIGHT = unit((-.5, -.8, .9))
flat = lambda p: (dot(p, RIGHT), dot(p, UP), dot(p, EYE))   # third: depth
key = lambda p: tuple(round(x, 4) for x in p)               # a place
SVG = ('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d" font-family="Helvetica,Arial,sans-serif">'
       '<rect width="100%%" height="100%%" fill="#fff"/>%s</svg>\n')


def shade(color, n):
    """the color of a face with the normal n in the light"""
    k = .62 + .38 * max(0, dot(n, LIGHT))
    return "#" + "".join("%02x" % int(int(color[i:i + 2], 16) * k) for i in (1, 3, 5))


def normal(q, away):
    """the unit normal of face q on the side of the direction away"""
    n = unit(cross(sub(q[1], q[0]), sub(q[2], q[0])))
    return n if dot(n, away) > 0 else tuple(-x for x in n)


def overlap(P, Q):
    """the common part of two convex polygons in the plane"""
    s = 1 if sum(a[0] * b[1] - b[0] * a[1] for a, b in zip([Q[-1]] + Q, Q)) > 0 else -1
    for a, b in zip([Q[-1]] + Q, Q):
        R = []
        side = lambda p: s * ((b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]))
        for p, q in zip([P[-1]] + P, P):
            u, v = side(p), side(q)
            if (u < 0) != (v < 0):
                R.append(tuple(x + u / (u - v) * (y - x) for x, y in zip(p, q)))
            if v >= 0:
                R.append(q)
        P = R
        if len(P) < 3:
            return []
    return P


class Tri:
    """a flat face in the plane of the picture, with its depth"""
    def __init__(self, q):
        self.p = [flat(a) for a in q]
        self.n = cross(sub(self.p[1], self.p[0]), sub(self.p[2], self.p[0]))
        self.box = [g(a[k] for a in self.p) for k in (0, 1) for g in (min, max)]

    def depth(self, x, y):
        return (dot(self.n, self.p[0]) - self.n[0] * x - self.n[1] * y) / self.n[2]


def back_to_front(T):
    """the numbers of the faces T in the order to draw them: of two that
    overlap in the picture, the one behind comes first"""
    behind = [set() for _ in T]
    for i, a in enumerate(T):
        for j, b in enumerate(T[:i]):
            if a.box[0] >= b.box[1] or b.box[0] >= a.box[1] or a.box[2] >= b.box[3] or b.box[2] >= a.box[3]:
                continue
            q = overlap([p[:2] for p in a.p], [p[:2] for p in b.p])
            if q and abs(sum(u[0] * v[1] - v[0] * u[1] for u, v in zip([q[-1]] + q, q))) > 1e-7:
                g = [sum(p[k] for p in q) / len(q) for k in (0, 1)]
                d = a.depth(*g) - b.depth(*g)
                if d > 1e-9:
                    behind[i].add(j)
                elif d < -1e-9:
                    behind[j].add(i)
    left, out = set(range(len(T))), []
    while left:
        r = [i for i in left if not behind[i] & left]
        r = sorted(r or [min(left)], key=lambda i: mean(T[i].p)[2])
        out += r
        left -= set(r)
    return out


class Panel:
    """a part of a figure; center: the place that comes to its middle"""
    def __init__(self, x0, y0, w, h, title, note, scale, center):
        self.w, self.h, self.scale, self.c, self.T = w, h, scale, flat(center), []
        self.o = ['<text x="%d" y="%d" font-weight="bold" font-size="14">%s</text><text x="%d" y="%d" font-size="12.5" fill="#444">%s</text>'
                  '<svg x="%d" y="%d" width="%d" height="%d">' % (x0 + 10, y0 + 18, title, x0 + 10, y0 + h + 42, note, x0, y0 + 26, w, h)]

    def at(self, p):
        q = flat(p)
        return self.w / 2 + self.scale * (q[0] - self.c[0]), self.h / 2 - self.scale * (q[1] - self.c[1])

    def line(self, P):
        return " ".join("%.1f,%.1f" % self.at(p) for p in P)

    def cells(self, L):
        """L: (type, places of the vertices, color) of each cell. Draws the
        faces that only one of the cells has, if they look to the eye"""
        n = {}
        for t, P, color in L:
            for f in FACES[t]:
                q = [P[k] for k in f]
                out = EYE if t in ("tri", "quad") else sub(mean(q), mean(P))
                n.setdefault(frozenset(map(key, q)), []).append((q, normal(q, out), color))
        # a quad can be bent: it is seen if one of its halves is
        seen = lambda q, m: dot(m, EYE) > 1e-6 or len(q) == 4 and dot(normal([q[0], q[2], q[3]], m), EYE) > 1e-6
        D = [v[0] for v in n.values() if len(v) == 1 and seen(*v[0][:2])]
        self.T = [Tri(q) for q, _, _ in D]
        for i in back_to_front(self.T):
            self.o.append('<polygon points="%s" fill="%s" stroke="#33485c" stroke-width=".8" stroke-linejoin="round"/>' % (self.line(D[i][0]), shade(D[i][2], D[i][1])))

    def seen(self, p):
        """no face is in front of the place p"""
        x, y, z = flat(p)
        for t in self.T:
            if t.box[0] < x < t.box[1] and t.box[2] < y < t.box[3] and t.depth(x, y) > z + 1e-6:
                a = t.p
                e = [(a[k][0] - a[k - 1][0]) * (y - a[k - 1][1]) - (a[k][1] - a[k - 1][1]) * (x - a[k - 1][0]) for k in range(len(a))]
                if min(e) > 0 or max(e) < 0:
                    return False
        return True

    def surface(self, F, keep):
        """the triangles i of F with keep(i), where they can be seen. They can
        go through cells: they are drawn in small parts, those not hidden"""
        E, K = set(), 24
        for i, (_, v) in enumerate(F.C):
            if not keep(i):
                continue
            q = F.places(i)
            E |= {tuple(sorted((v[k - 1], v[k]))) for k in range(3)}
            at = lambda a, b: tuple(u + (v - u) * a / K + (w - u) * b / K for u, v, w in zip(*q))
            P = [(at(a, b), at(a + 1, b), at(a, b + 1)) for a in range(K) for b in range(K - a)]
            P += [(at(a + 1, b), at(a + 1, b + 1), at(a, b + 1)) for a in range(K) for b in range(K - 1 - a)]
            S = [p for p in P if self.seen(mean(p))]
            S = [q] if len(S) == len(P) else S
            if S:
                self.o.append('<path d="%s" fill="%s" stroke="%s" stroke-width=".3"/>' % ("".join("M" + self.line(p) + "Z" for p in S), *[shade("#f76707", normal(q, EYE))] * 2))
        d = ""
        for a, b in sorted(E):
            P = [tuple(u + (v - u) * k / K for u, v in zip(F.V[a], F.V[b])) for k in range(K + 1)]
            on = [self.seen(tuple(u + .0015 * e for u, e in zip(mean(P[k:k + 2]), EYE))) for k in range(K)] + [False]
            for k in range(K):
                if on[k] and (k == 0 or not on[k - 1]):
                    d += "M" + self.line((P[k], P[on.index(False, k)]))
        self.o.append('<path d="%s" fill="none" stroke="#8a2c00" stroke-width="1.6" stroke-linecap="round"/>' % d)

    def dot(self, p, color, r=4):
        self.o.append('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="%s" stroke="#5c1a00" stroke-width=".8"/>' % (*self.at(p), r, color))

    def path(self, P, color, width=1.2):
        self.o.append('<polyline points="%s" fill="none" stroke="%s" stroke-width="%.1f" stroke-linejoin="round"/>' % (self.line(P), color, width))

    def text(self, p, s):
        self.o.append('<text x="%.1f" y="%.1f" font-size="13" font-weight="bold" text-anchor="middle" fill="#1f2328">%s</text>' % (*self.at(p), s))

    def done(self):
        return "".join(self.o) + "</svg>"
