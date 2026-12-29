#!/usr/bin/env python3
"""make_addmesh_figures.py

Draws the figures of the manual page ADDMESH and of the demo addmesh / amr
from meshes that LaGriT made. Python 3, standard library only.

  1. run test/suite/test_addmesh/run_addmesh_tests.sh: its folder work has
     the AVS files for the first two figures
  2. LAGRIT=/path/to/lagrit python3 make_addmesh_figures.py
     runs addmesh_excavate.lgi and the input of the demo in that folder
     for the last two, and draws all

  addmesh_options.svg    merge, delete, add, amr, pyramid
  addmesh_match.svg      three points of mesh2 come to three of mesh1
  addmesh_excavate.svg   the hole, and the surface connected into it
  ../../demos/output/addmesh_amr.svg   two levels of refinement
"""
import math
import os
import shutil
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, "../../../../../test/suite/test_addmesh")
sys.path.insert(0, SUITE)
sys.dont_write_bytecode = True
from check_addmesh import FACES, Mesh, circum, mean, view  # noqa: E402

BLUE, ORANGE, GREEN, RED = "#9cc3e6", "#f6b26b", "#b6d7a8", "#e06666"
WORK = os.path.join(SUITE, "work")
DEMO = os.path.join(HERE, "../../demos")
W = lambda f: Mesh(os.path.join(WORK, f + ".inp"))

# the meshes of the last two figures
shutil.copy(os.path.join(SUITE, "surf.inp"), WORK)
for deck in (os.path.join(HERE, "addmesh_excavate.lgi"), os.path.join(DEMO, "input/lagrit_input_amr.txt")):
    with open(deck) as f:
        out = subprocess.run([os.environ["LAGRIT"]], stdin=f, stdout=subprocess.PIPE, cwd=WORK, universal_newlines=True).stdout
    if "LaGriT successfully completed" not in out or "ERROR" in out:
        sys.exit("LaGriT did not finish " + deck)


def panel(x0, w, h, title, note, layers, points=()):
    """layers: (mesh, color of a cell(i, type, itetclr) or None to leave it
    out, shift); only the outside of each layer is drawn.
    points: (place, text, dx, dy, hidden): an open circle if hidden"""
    V = [tuple(a + b for a, b in zip(p, s)) for m, c, s in layers for p in m.V]
    at, Z = view(V, w, h - 30)
    o = ['<g transform="translate(%d,0)"><text x="8" y="18" font-weight="bold" font-size="14">%s</text>' % (x0, title)]
    P = []
    for m, color, s in layers:
        n, D = {}, []
        for i, (t, c) in enumerate(m.C):
            col = color(i, t, m.clr[i], mean(m.places(i)))
            if col:
                for f in FACES[t]:
                    q = [c[k] for k in f]
                    n[frozenset(q)] = n.get(frozenset(q), 0) + 1
                    D.append((q, col))
        for q, col in D:
            if n[frozenset(q)] == 1:
                Q = [tuple(a + b for a, b in zip(m.V[j], s)) for j in q]
                P.append((sum(map(Z, Q)) / len(Q), '<polygon points="%s" fill="%s" stroke="#33485c" stroke-width=".6"/>' % (" ".join("%.1f,%.1f" % (at(p)[0], at(p)[1] + 18) for p in Q), col)))
    o += [s for _, s in sorted(P)]
    for p, t, dx, dy, hid in points:
        x, y = at(p)[0], at(p)[1] + 18
        o.append('<circle cx="%.1f" cy="%.1f" r="4" fill="%s" stroke="#c00000" stroke-width="1.8"/><text x="%.1f" y="%.1f" font-size="14" font-weight="bold" fill="#c00000">%s</text>' % (x, y, "#fff" if hid else "#c00000", x + dx, y + dy, t))
    o.append('<text x="8" y="%d" font-size="12.5" fill="#444">%s</text></g>' % (h - 8, note))
    return "".join(o)


def write(name, h, panels):
    x, body = 0, ""
    for w, *p in panels:
        body += panel(x, w, h, *p)
        x += w
    with open(os.path.join(HERE, name), "w") as f:
        f.write('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d" font-family="Helvetica,Arial,sans-serif">'
                '<rect width="100%%" height="100%%" fill="#fff"/>%s</svg>\n' % (x, h, x, h, body))


O = (0, 0, 0)
by = lambda *c: (lambda i, t, k, g: c[k - 1])
cut = lambda y, *c: (lambda i, t, k, g: c[k - 1] if g[1] > y else None)

write("addmesh_options.svg", 250, [
    (215, "merge", "mesh1 blue, mesh2 orange", [(W("am02_hex_tet"), by(BLUE, ORANGE), O)]),
    (215, "delete", "cut open: mesh1 without the overlap", [(W("am05_hh_c"), cut(.5, BLUE), O)]),
    (215, "add", "cut open: refined around mesh2", [(W("am06_cdef"), cut(.5, BLUE, ORANGE), O)]),
    (215, "amr", "cut open: refined two times", [(W("amr_leaves"), cut(4, BLUE, ORANGE, "#ffe08a"), O)]),
    (215, "pyramid", "cut open: tets, pyramids, hexes", [(W("am09_c"), lambda i, t, k, g: (GREEN if t == "pyr" else BLUE if t == "tet" else ORANGE) if g[1] > .5 else None, O)])])

A, B, N = W("am04_a"), W("am04_b"), W("am04_mh")
S = (0, 2.2, 0)
put = lambda p, s=O: tuple(a + b for a, b in zip(p, s))
write("addmesh_match.svg", 300, [
    (520, "mesh1 (blue) and mesh2 (orange)", "points 1, 2, 3 of mesh1; 4, 5, 6 of mesh2 (6 is behind)", [(A, lambda *a: BLUE, O), (B, lambda *a: ORANGE, S)],
     [(A.V[26], "1", 6, -6, False), (A.V[24], "2", -14, -6, False), (A.V[20], "3", 6, 14, False), (put(B.V[0], S), "4", -14, 14, False), (put(B.V[2], S), "5", 4, 18, False), (put(B.V[6], S), "6", 8, 4, True)]),
    (330, "mesh3", "4 is on 1, 5 on 2, 6 on 3; half as large; open circle: behind", [(N, lambda i, t, k, g: BLUE if i < 8 else ORANGE, O)],
     [(A.V[26], "1, 4", 7, -2, False), (A.V[24], "2, 5", -32, -4, True), (A.V[20], "3, 6", 7, 14, False)])])



# ---- the other two figures are drawn in light and shadow. Of two faces
# that overlap in the picture the one in front hides the other, exactly.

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
                n.setdefault(frozenset(map(key, q)), []).append((q, normal(q, sub(mean(q), mean(P))), color))
        D = [v[0] for v in n.values() if len(v) == 1 and dot(v[0][1], EYE) > 1e-6]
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

    def text(self, p, s):
        self.o.append('<text x="%.1f" y="%.1f" font-size="13" font-weight="bold" text-anchor="middle" fill="#1f2328">%s</text>' % (*self.at(p), s))

    def done(self):
        return "".join(self.o) + "</svg>"


# ---- addmesh_excavate.svg: crinkle cuts. The tets with their middle in
# front of the plane y = CUT are left out, all others are drawn whole.
# mesh2 is cut along its edges at y = EDGE, and the tets on its triangles
# are left out or drawn with them.

CUT, EDGE = .56, .5
F = W("ex_mesh2")
SURF = {frozenset(map(key, F.places(i))): mean(F.places(i))[1] > EDGE for i in range(len(F.C))}


def crinkle(M):
    """the cells of M behind the cut; yellow: with a triangle of mesh2"""
    L = []
    for i, (t, _) in enumerate(M.C):
        P = M.places(i)
        own = [SURF[k] for k in (frozenset(key(P[k]) for k in f) for f in FACES[t]) if k in SURF]
        if all(own) if own else mean(P)[1] > CUT:
            L.append((t, P, YELLOW if own else "#a9cdec"))
    return L


S = lambda i: mean(F.places(i))[1] > EDGE
ALL, NEAR, body = (.5, .74, .5), (.5, .5, .5), ""
for x, y, name, title, note, scale, center in (
        (0, 0, "ex_mesh1", "mesh1 (blue) and mesh2 (orange)", "the tets in front are left out, all others are whole", 330, ALL),
        (490, 0, "ex_hole", "addmesh / excavate", "circles: circumscribed spheres; no vertex is left in one", 330, ALL),
        (0, 480, "ex_connect", "addmesh / excavate / ... / connect", "yellow: new tets with a triangle of mesh2 as a face", 330, ALL),
        (490, 480, "ex_connect", "connect, close-up", "the edges of mesh2 are edges of the tets", 700, NEAR)):
    p = Panel(x, y, 480, 420, title, note, scale, center)
    p.cells(crinkle(W(name)))
    p.surface(F, S)
    if name == "ex_hole":
        for i in range(len(F.C)):       # the spheres of the front row
            c, r = circum(F.places(i))
            if not EDGE < mean(F.places(i))[1] < EDGE + .075:
                continue
            p.o.append('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="#fff3bf" fill-opacity=".12" stroke="#5c3c00" stroke-width="1"/>' % (*p.at(c), r * scale))
    body += p.done()
with open(os.path.join(HERE, "addmesh_excavate.svg"), "w") as f:
    f.write(SVG % (980, 950, 980, 950, body))


# ---- addmesh_amr.svg: the meshes, the result cut open, and one refined
# cell with its children pulled apart, with their numbers

AMR = W("amr_out")
COL = {1: "#a9cdec", 2: "#f6b26b", 3: YELLOW}
PAR, KID, LEV = [[int(v) for v in AMR.B[a]] for a in ("itetpar", "itetkid", "itetlev")]
cells = lambda M, keep=lambda g: True: [(t, M.places(i), COL[M.clr[i]]) for i, (t, _) in enumerate(M.C) if keep(mean(M.places(i)))]
MID, body = (4, 4, 4), ""
corner = lambda g: g[1] > 4 or (g[0] > 4 and g[2] < 4)
M1, M2, M3 = W("amr_mesh1"), W("amr_mesh2"), W("amr_mesh3")
p = Panel(0, 0, 320, 330, "mesh1", "8 x 8 x 8 cells of size 1", 27, MID)
p.cells(cells(M1))
body += p.done()
p = Panel(330, 0, 320, 330, "mesh2 (orange) and mesh3 (yellow)", "cells of size 1/2 and 1/4, at the same scale", 27, MID)
move = lambda L, d: [(t, [tuple(a + b for a, b in zip(q, d)) for q in P], c) for t, P, c in L]
p.cells(move(cells(M2), (-1.7, 0, 1.2)) + move(cells(M3), (2.6, 0, -2.2)))
body += p.done()
i = next(i for i in range(len(PAR)) if LEV[i] == 1 and not KID[i])
i = PAR[i] - 1
kids = [k for k in range(len(PAR)) if PAR[k] == i + 1]
assert len(kids) == 8 and KID[i] == kids[0] + 1
c = mean(AMR.places(i))
p = Panel(660, 0, 320, 330, "one refined cell and its children", "itetkid of %d is %d; itetpar of all 8 is %d" % (i + 1, KID[i], i + 1), 75, c)
out = lambda k: tuple(1.0 * (a - b) + d for a, b, d in zip(mean(AMR.places(k)), c, (.75, 0, -.55)))
own = move([("hex", AMR.places(i), COL[1])], (-1.0, 0, .75))
p.cells(own + [move([("hex", AMR.places(k), COL[2])], out(k))[0] for k in kids])
front = lambda P: (mean(P)[0], min(q[1] for q in P), mean(P)[2] - .05)
p.text(front(own[0][1]), i + 1)
for k in kids:
    P = move([("hex", AMR.places(k), 0)], out(k))[0][1]
    if p.seen(tuple(a + .01 * e for a, e in zip(front(P), EYE))):
        p.text(front(P), k + 1)
body += p.done()
L = W("amr_leaves")
p = Panel(0, 390, 480, 470, "the result, cut open", "colors: itetclr of the cells that are not refined", 40, MID)
p.cells(cells(L, corner))
body += p.done()
p = Panel(490, 390, 480, 470, "close-up", "each refined cell became 8 cells", 100, (4, 4, 4.3))
p.cells(cells(L, corner))
body += p.done()
with open(os.path.join(DEMO, "output/addmesh_amr.svg"), "w") as f:
    f.write(SVG % (980, 910, 980, 910, body))
