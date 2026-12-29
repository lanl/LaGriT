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
import os
import shutil
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, "../../../../../test/suite/test_addmesh")
sys.path[:0] = [HERE, SUITE]
sys.dont_write_bytecode = True
from check_addmesh import FACES, Mesh, circum, mean, view  # noqa: E402
from mesh_draw import EYE, SVG, YELLOW, Panel, key  # noqa: E402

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
