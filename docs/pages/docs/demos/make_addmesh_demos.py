#!/usr/bin/env python3
"""make_addmesh_demos.py

Draws the figures of the addmesh demos, output/addmesh_<option>.svg, and
of each one the small picture for the tables, output/addmesh_<option>_tn.svg.

  LAGRIT=/path/to/lagrit python3 make_addmesh_demos.py

runs input/lagrit_input_*.txt in a temporary folder and draws the meshes.
The figure of addmesh / amr is made by ../commands/figures/
make_addmesh_figures.py; only its small picture is made here.
Python 3, standard library only.
"""
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.join(HERE, "../commands/figures"))
from mesh_draw import EYE, SVG, YELLOW, Panel, mean  # noqa: E402
from check_addmesh import Mesh  # noqa: E402

WORK = tempfile.mkdtemp()
W = lambda f: Mesh(os.path.join(WORK, f + ".inp"))
BLUE, ORANGE = "#a9cdec", "#f6b26b"
COLORS = (BLUE, ORANGE, YELLOW, "#b6d7a8", "#d5a6bd", "#c9c2ec")


def run(name):
    """run the input of a demo"""
    with open(os.path.join(HERE, "input/lagrit_input_%s.txt" % name)) as f:
        out = subprocess.run([os.environ["LAGRIT"]], stdin=f, stdout=subprocess.PIPE, cwd=WORK, universal_newlines=True).stdout
    if "LaGriT successfully completed" not in out or "ERROR" in out:
        sys.exit("LaGriT did not finish the input of " + name)


def cells(M, color=None, keep=lambda g: True, move=(0, 0, 0)):
    """the cells of M with their middle g where keep(g) is true; color: one
    for all, else by itetclr"""
    L = []
    for i, (t, _) in enumerate(M.C):
        P = M.places(i)
        if keep(mean(P)):
            L.append((t, [tuple(a + b for a, b in zip(p, move)) for p in P], color or COLORS[(M.clr[i] - 1) % len(COLORS)]))
    return L


def write(name, w, h, panels, small):
    """panels: (x, y, w, h, title, note, scale, center, what to draw);
    small: the number of the panel for the small picture"""
    body = ""
    for x, y, pw, ph, title, note, scale, center, draw in panels:
        p = Panel(x, y, pw, ph, title, note, scale, center)
        draw(p)
        body += p.done()
    with open(os.path.join(HERE, "output/addmesh_%s.svg" % name), "w") as f:
        f.write(SVG % (w, h, w, h, body))
    x, y, pw, ph, _, _, scale, center, draw = panels[small]
    k = 250 / max(pw, ph)
    p = Panel(0, -26, round(pw * k), round(ph * k), "", "", scale * k, center)
    draw(p)
    with open(os.path.join(HERE, "output/addmesh_%s_tn.svg" % name), "w") as f:
        f.write(SVG % (p.w, p.h, p.w, p.h, p.done()))


MID = (.5, .5, .5)
half = lambda g: g[1] > .5

# ---- add
run("add")
A, B, N, C = W("add_mesh1"), W("add_mesh2"), W("add_out"), W("add_connect")
OLD = {frozenset(tuple(round(x, 4) for x in q) for q in P): c for _, P, c in cells(N)}
gap = lambda L: [(t, P, OLD.get(frozenset(tuple(round(x, 4) for x in q) for q in P), YELLOW)) for t, P, _ in L]
CUT = (.5, .74, .5)
write("add", 980, 950, [
    (0, 0, 480, 420, "mesh1", "large tets", 285, MID, lambda p: p.cells(cells(A))),
    (490, 0, 480, 420, "mesh2", "small tets, at the same scale", 285, MID, lambda p: p.cells(cells(B))),
    (0, 480, 480, 420, "addmesh / add, cut open", "mesh1 is refined around mesh2; a gap is left", 330, CUT, lambda p: p.cells(cells(N, None, half))),
    (490, 480, 480, 420, "after connect, cut open", "yellow: tets that were not there before", 330, CUT, lambda p: p.cells(gap(cells(C, None, half))))], 2)

# ---- delete
run("delete")
A, B, N = W("del_mesh1"), W("del_mesh2"), W("del_out")
BOTH = lambda p: p.cells(cells(A, BLUE) + cells(B, ORANGE, lambda g: not 0 < g[1] < 1))
write("delete", 980, 390, [
    (0, 0, 320, 340, "mesh1 (blue) and mesh2 (orange)", "a box of hexes goes through a cube of tets", 220, MID, BOTH),
    (330, 0, 320, 340, "addmesh / delete", "the tets that overlapped mesh2 are gone", 220, MID, lambda p: p.cells(cells(N))),
    (660, 0, 320, 340, "cut open", "the tunnel goes through to the back", 220, (.5, .7, .5), lambda p: p.cells(cells(N, None, lambda g: g[1] > .45)))], 1)

# ---- intersect
run("inter")
A, B = W("int_mesh1"), W("int_mesh2")
IN = [v for v, m in zip(A.V, A.imt) if m == 2]


def outline(p):
    """the edges of mesh2 and the vertices of the pset"""
    for a in (0, 1):                # the cube, thin
        p.path([(0, a, 0), (1, a, 0), (1, a, 1), (0, a, 1), (0, a, 0)], "#7f9bb3")
    for x, z in ((0, 0), (1, 0), (1, 1), (0, 1)):
        p.path([(x, 0, z), (x, 1, z)], "#7f9bb3")
    y = [min(v[1] for v in B.V), max(v[1] for v in B.V)]
    E = [v for v in B.V if v[1] == y[0]]
    ring = [E[0], E[2], E[8], E[6], E[0]]
    back = [(a, y[1], c) for a, _, c in ring]
    p.path(ring, "#b45309", 2)
    p.path(back, "#b45309", 2)
    for a, b in zip(ring[:4], back[:4]):
        p.path([a, b], "#b45309", 2)
    for v in sorted(IN, key=lambda v: sum(a * b for a, b in zip(v, EYE))):
        p.dot(v, "#f76707")


write("intersect", 980, 470, [
    (0, 0, 480, 420, "mesh1 (blue) and mesh2 (orange)", "a box of hexes goes through a cube of tets", 285, MID, BOTH),
    (490, 0, 480, 420, "the pset of addmesh / intersect", "the %d vertices of mesh1 that are in mesh2" % len(IN), 285, MID, outline)], 1)

# ---- append
run("append")
A, B, N = W("app_mesh1"), W("app_mesh2"), W("app_out")


def layers(*what):
    """what: (mesh, shift); the itetclr of each layer is written on it"""
    def draw(p):
        p.cells([c for M, s in what for c in cells(M, None, move=s)])
        for M, s in what:
            for k in sorted(set(M.clr)):
                G = [mean(M.places(i)) for i in range(len(M.C)) if M.clr[i] == k]
                g = mean(G)
                p.text((g[0] + s[0], s[1], g[2] + s[2] - .03), k)
    return draw


write("append", 980, 400, [
    (0, 0, 480, 350, "mesh1 and mesh2", "the numbers: itetclr", 165, (1.2, .5, .5), layers((A, (0, 0, 0)), (B, (.4, 0, 0)))),
    (490, 0, 480, 350, "addmesh / append", "2, the largest of mesh1, is added to those of mesh2", 185, (1, .5, .5), layers((N, (0, 0, 0))))], 1)

# ---- match
run("match")
A, N = W("mat_piece"), W("mat_out")
V = A.V
FIRST, LAST = [(V[k], s) for k, s in ((0, "1"), (3, "4"), (12, "13"))], [(V[k], s) for k, s in ((64, "65"), (67, "68"), (76, "77"))]


def piece(p):
    """the piece with the numbers of the vertices used by match"""
    p.cells(cells(A))
    for v, s in FIRST + LAST:
        p.dot(v, "#f76707" if p.seen(tuple(a + .01 * e for a, e in zip(v, EYE))) else "#fff")
        a, b = p.at(v)
        p.o.append('<text x="%.1f" y="%.1f" font-size="13" font-weight="bold" fill="#8a2c00">%s</text>' % (a + 7, b - 6, s))


write("match", 980, 520, [
    (0, 0, 480, 470, "one piece", "corners of the first face: 1, 4, 13; of the last face: 65, 68, 77", 250, mean(V), piece),
    (490, 0, 480, 470, "addmesh / match, 35 times", "each copy is turned by 30 degrees and 0.94 times as large", 112, (.12, 0, .1), lambda p: p.cells(cells(N)))], 1)

# ---- merge
run("merge")
A, B, C, N = W("mer_1"), W("mer_2"), W("mer_3"), W("mer_out")
F = lambda *L: (lambda p: p.cells([c for M in L for c in cells(M)]))
write("merge", 980, 660, [
    (0, 0, 240, 165, "mo_fault1", "itetclr 1", 140, (.6, .05, .45), F(A)),
    (0, 220, 240, 165, "mo_fault2", "itetclr 2", 140, (1.1, 1, .5), F(B)),
    (0, 440, 240, 165, "mo_fault3", "itetclr 3", 140, (1.75, 1.65, .55), F(C)),
    (260, 0, 720, 610, "mo_all, after three merges", "one mesh object with 189 vertices and 288 triangles", 250, (1.15, .9, .55), F(N))], 3)

# ---- the small picture of amr
run("amr")
L = W("amr_leaves")
p = Panel(0, -26, 250, 250, "", "", 21, (4, 4, 4))
p.cells(cells(L, None, lambda g: g[1] > 4 or g[0] > 4 and g[2] < 4))
with open(os.path.join(HERE, "output/addmesh_amr_tn.svg"), "w") as f:
    f.write(SVG % (250, 250, 250, 250, p.done()))
