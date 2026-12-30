#!/usr/bin/env python3
"""make_demo_figures.py

Draws the figures of the demos, output/demo_<name>.svg, and small ones for
the table of the page index.md, output/demo_<name>_tn.svg.

  LAGRIT=/path/to/lagrit python3 make_demo_figures.py [name ...]

runs input/lagrit_input_*.txt in a temporary folder, with dump / avs in
place of dump / gmv, and draws the meshes. The figures of addmesh are made
by make_addmesh_demos.py. Python 3, standard library only.
"""
import math
import os
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.join(HERE, "../commands/figures"))
import mesh_draw as md  # noqa: E402
from mesh_draw import SVG, Panel, cross, dot, mean, unit  # noqa: E402
from check_addmesh import Mesh  # noqa: E402

BLUE, ORANGE, YELLOW, GREEN = "#a9cdec", "#f6b26b", "#ffe08a", "#b6d7a8"
COLORS = (BLUE, ORANGE, GREEN, YELLOW, "#d5a6bd", "#c9c2ec")
WORK = tempfile.mkdtemp()
MID = (.5, .5, .5)


def look(*eye):
    """the direction from the picture to the eye"""
    md.EYE = unit(eye)
    md.RIGHT = unit(cross((0, 0, 1), md.EYE)) if abs(md.EYE[2]) < .999 else (1, 0, 0)
    md.UP = cross(md.EYE, md.RIGHT)


def run(name, path=None, change=()):
    """run the input of a demo"""
    for f in os.listdir(os.path.join(HERE, "input")):
        if f.startswith("input_") and f.endswith(".inp"):
            shutil.copy(os.path.join(HERE, "input", f), WORK)
    t = open(os.path.join(HERE, path or "input/lagrit_input_%s.txt" % name)).read()
    t = re.sub(r"dump */? *gmv */? *([A-Za-z0-9_]+)\.gmv", r"dump/avs/\1.inp", t)
    for a, b in change:
        if a not in t:
            sys.exit("%s: no %s" % (name, a))
        t = t.replace(a, b)
    out = subprocess.run([os.environ["LAGRIT"]], input=t, stdout=subprocess.PIPE, cwd=WORK, universal_newlines=True).stdout
    if "LaGriT successfully completed" not in out or "ERROR" in out:
        sys.exit("LaGriT did not finish the input of " + name)


def mesh(f):
    return Mesh(os.path.join(WORK, f + ".inp"))


def cells(M, color=None, keep=lambda g: True):
    """the cells of M with their middle g where keep(g) is true; color: one
    for all, else by itetclr"""
    P = [(t, M.places(i), color or COLORS[(M.clr[i] - 1) % len(COLORS)]) for i, (t, _) in enumerate(M.C)]
    return [c for c in P if keep(mean(c[1]))]


def solid(M, color=None, keep=lambda g: True):
    return lambda p: p.cells(cells(M, color, keep))


def points(V, color, r=3.2, box=None, lines=()):
    """dots, larger and darker near the eye; box: its edges behind them"""
    def draw(p):
        if box:
            (a, b), k = box, 0
            c = [tuple((a, b)[i >> j & 1][j] for j in range(3)) for i in range(8)]
            for i in range(8):
                for j in range(3):
                    if not i >> j & 1:
                        p.path([c[i], c[i | 1 << j]], "#9aa7b4", 1)
        for L, col, w in lines:
            p.path(L, col, w)
        z = [dot(v, md.EYE) for v in V]
        lo, hi = min(z), max(z)
        for k in sorted(range(len(V)), key=lambda k: z[k]):
            s = (z[k] - lo) / (hi - lo) if hi > lo else 1
            h = color if isinstance(color, str) else color(k)
            h = "#" + "".join("%02x" % int(255 - (255 - int(h[i:i + 2], 16)) * (.45 + .55 * s)) for i in (1, 3, 5))
            p.o.append('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="%s"/>' % (*p.at(V[k]), r * (.7 + .3 * s), h))
    return draw


def write(name, w, h, panels, small=None):
    """panels: (x, y, w, h, title, note, scale, center, what to draw);
    small: the number of the panel for the small picture"""
    body = ""
    for x, y, pw, ph, title, note, scale, center, draw in panels:
        p = Panel(x, y, pw, ph, title, note, scale, center)
        draw(p)
        body += p.done()
    with open(os.path.join(HERE, "output/demo_%s.svg" % name), "w") as f:
        f.write(SVG % (w, h, w, h, body))
    if small is not None:
        x, y, pw, ph, _, _, scale, center, draw = panels[small]
        k = 228 / pw
        p = Panel(0, -26, round(pw * k), round(ph * k), "", "", scale * k, center)
        draw(p)
        with open(os.path.join(HERE, "output/demo_%s_tn.svg" % name), "w") as f:
            f.write(SVG % (p.w, p.h, p.w, p.h, p.done()))
    print("demo_%s.svg" % name)


DARK, RED = "#1f5f99", "#d9480f"
VIEW, TOP = (-.3, -1, .35), (0, 0, 1)
FIG = {}


def fig(f):
    FIG[f.__name__] = f
    return f


@fig
def connect2d():
    # the input file is on the page
    t = open(os.path.join(HERE, "main_2d_connect.md")).read()
    t = t.split("```")[1]
    k = t.index("\nconnect") + 1
    t = t[:k] + "dump / avs / pts.inp / mo_tri\n" + t[k:]
    with open(os.path.join(WORK, "c2.txt"), "w") as f:
        f.write(t + "\nfinish\n")
    run("2d_connect", os.path.join(WORK, "c2.txt"))
    P, M = mesh("pts"), mesh("tri")
    look(*TOP)
    out = lambda k: RED if M.A["itp1"][k] == 10 else DARK

    def both(p):
        solid(M, BLUE)(p)
        points(M.V, out, 5)(p)
    write("2d_connect", 980, 490, [
        (0, 0, 480, 440, "the points", "%d points, some of them random" % len(P.V), 390, (.5, .5, 0), points(P.V, DARK, 5)),
        (490, 0, 480, 440, "connect", "%d triangles; red: vertices on the boundary, itp1 = 10" % len(M.C), 390, (.5, .5, 0), both)], 1)


@fig
def rotatept():
    run("rotatept")
    look(-.45, -1, .55)
    A, B, C = [mesh(f) for f in ("output1", "output2", "output3")]
    ring = [[(10 * math.cos(a * math.pi / 30), 10 * math.sin(a * math.pi / 30), 0) for a in range(61)]]
    draw = lambda M: points(M.V, DARK, 4, None, [(ring[0], "#9aa7b4", 1), ([(0, 0, -5), (0, 0, 5)], "#9aa7b4", 1)])
    write("rotatept", 980, 390, [
        (330 * i, 0, 320, 340, t, n, 14, (0, 0, 0), draw(M)) for i, (M, t, n) in enumerate(((A, "the points", "four arms, at z = 0 and z = 2"), (B, "phi = 30", "turned about the z axis"), (C, "theta = 15", "turned about the y axis")))], 2)


@fig
def createpts():
    look(*VIEW)
    U = ((0, 0, 0), (1, 1, 1))
    run("createxyz")
    M = mesh("output_createxyz")
    write("createpts1", 480, 450, [(0, 0, 480, 400, "createpts / xyz", "%d vertices, closer to each other near x = 0" % len(M.V), 270, MID, points(M.V, DARK, 5, U))])
    run("creatertz")
    M = mesh("output_creatertz")
    look(-.6, -1, .5)
    write("createpts2", 480, 450, [(0, 0, 480, 400, "createpts / rtz", "%d vertices; r from 0 to 3, theta from 0 to 45, z from 0 to 10" % len(M.V), 33, (1.5, 1, 5), points(M.V, DARK, 4, ((0, 0, 0), (3, 2.1213, 10))))])
    run("creatertp")
    M = mesh("output_creatertp")
    look(-.3, -1, .6)
    write("createpts3", 480, 450, [(0, 0, 480, 400, "createpts / rtp", "%d vertices on a sphere, from the z axis down to 45 degrees" % len(M.V), 195, (0, 0, .35), points(M.V, DARK, 4, None, [([(0, 0, 0), (0, 0, 1.25)], "#9aa7b4", 1), (circle(1, 0), "#9aa7b4", 1), (arc(1), "#9aa7b4", 1)]))])
    run("createbrick")
    M = mesh("output_createbrick")
    look(-.55, -1, .45)
    write("createpts4", 980, 450, [
        (0, 0, 480, 400, "createpts / brick / xyz", "%d hexes, colored by the plane that cuts the box" % len(M.C), 250, MID, solid(M)),
        (490, 0, 480, 400, "the lower material", "the interface follows the plane in steps", 250, MID, lambda p: p.cells([c for c, k in zip(cells(M), M.clr) if k == 2]))])
    for n, f in ((5, "createsphere"), (6, "createsphere2")):
        run(f)
        M = mesh("output_" + f)
        look(-.3, -1, .45)
        m = [int(v) for v in M.A["imt1"]]
        write("createpts%d" % n, 480, 450, [(0, 0, 480, 400, "createpts / sphere / " + ("diamond" if n == 5 else "2"), "%d vertices%s; the colors: imt" % (len(M.V), " of one diamond" if n == 5 else " on five shells"),
              60 if n == 6 else 95, (0, 0, 0) if n == 6 else tuple((min(v[k] for v in M.V) + max(v[k] for v in M.V)) / 2 for k in range(3)),
              points(M.V, lambda k, m=m: [DARK, "#d9822b", "#4b9b4b", "#7a4b9b"][(m[k] - 1) % 4], 3.4))], 0 if n == 6 else None)
    run("createbrick2")
    M = mesh("output_createbrick2")
    look(-.55, -1, .45)
    c = tuple((min(v[k] for v in M.V) + max(v[k] for v in M.V)) / 2 for k in range(3))
    write("createpts7", 480, 450, [(0, 0, 480, 400, "quadxyz and createpts / brick", "%d hexes between eight given corners" % len(M.C), 215, c, solid(M, BLUE))])
    run("createsphere3")
    M = mesh("output_createsphere3")
    look(-.2, -1, .42)
    write("createpts8", 980, 450, [
        (0, 0, 480, 400, "createpts / sphere / 8", "%d hexes" % len(M.C), 185, (0, 0, 0), solid(M, BLUE)),
        (490, 0, 480, 400, "cut open", "four layers of hexes; the middle is empty", 185, (0, 0, 0), solid(M, BLUE, lambda g: g[1] > 0 or g[2] < 0))])
    run("createrandom")
    M = mesh("output_createrandom")
    look(*VIEW)
    write("createpts9", 480, 450, [(0, 0, 480, 400, "createpts / random / xyz", "%d random vertices" % len(M.V), 270, MID, points(M.V, DARK, 3, U))])


def circle(r, z, n=72):
    return [(r * math.cos(2 * math.pi * k / n), r * math.sin(2 * math.pi * k / n), z) for k in range(n + 1)]


def arc(r, n=48):
    return [(r * math.cos(math.pi * k / n), 0, r * math.sin(math.pi * k / n)) for k in range(n + 1)]


@fig
def regnpts():
    run("regnpts", change=(("dump/avs/output.inp", "rmpoint/compress\ndump/avs/output.inp"),))
    M = mesh("output")
    look(*VIEW)
    inner = [i for i in range(len(M.C)) if all(.249 < x < .751 for x in mean(M.places(i)))]
    col = [ORANGE if i in inner else BLUE for i in range(len(M.C))]
    T = [(t, M.places(i), col[i]) for i, (t, _) in enumerate(M.C)]
    I = lambda v: all(.249 < x < .751 for x in v)
    U = ((0, 0, 0), (1, 1, 1))

    def mix(p):
        points([v for v in M.V if not I(v)], DARK, 3.6, U)(p)
        p.cells([T[i] for i in inner])
    write("regnpts", 980, 390, [
        (0, 0, 320, 340, "the points of regnpts", "blue: outer region, orange: inner region", 200, MID, points(M.V, lambda k: RED if I(M.V[k]) else DARK, 4, U)),
        (330, 0, 320, 340, "the inner region", "tets, and the points of the outer region", 200, MID, mix),
        (660, 0, 320, 340, "both regions, cut open", "%d tets" % len(M.C), 200, MID, lambda p: p.cells([c for c in T if mean(c[1])[1] > .5 or c[2] == ORANGE]))], 2)


@fig
def triangulate():
    run("tri")
    look(*TOP)

    def polygon(M, tri):
        def draw(p):
            n = len(M.V)
            if tri:
                solid(M, BLUE)(p)
            else:
                p.path(M.V + M.V[:1], "#1f5f99", 1.6)
            for k, v in enumerate(M.V):
                p.dot(v, YELLOW, 9)
                p.text((v[0], v[1] - .24, 0), k + 1)
        return draw
    A, B = mesh("output_tri1"), mesh("output_tri2")
    write("triangulate", 980, 390, [
        (0, 0, 240, 340, "concave polygon", "%d vertices" % len(A.V), 14.5, (5, 10, 0), polygon(A, 0)), (245, 0, 240, 340, "triangulate", "%d triangles" % len(A.C), 14.5, (5, 10, 0), polygon(A, 1)),
        (490, 0, 240, 340, "convex polygon", "%d vertices" % len(B.V), 14.5, (5, 10, 0), polygon(B, 0)), (735, 0, 240, 340, "triangulate", "%d triangles" % len(B.C), 14.5, (5, 10, 0), polygon(B, 1))], 1)


@fig
def dump():
    run("dump")
    look(*VIEW)
    M = mesh("output")
    ex = lambda s: lambda p: p.cells([(t, [tuple(a + s * (g - .5) for a, g in zip(v, mean(P))) for v in P], COLORS[i]) for i, (t, P, _) in enumerate(cells(M))])
    write("dump", 700, 400, [(0, 0, 340, 350, "input_unit_tet.inp", "a cube of %d tets" % len(M.C), 200, MID, ex(0)), (350, 0, 340, 350, "the tets, moved apart", "", 150, MID, ex(.8))], 0)


@fig
def hextotet():
    run("hextotet", "output/grid2grid_wave_tet5.in.txt", (("dump hex_stack.gmv mohex", ""), ("dump/avs/tmp_stack_layers.inp mo_stack", ""), ("dump / surf_wave.gmv / mosurf", ""), ("resetpts/itp\ncmo/select/motet5", "resetpts/itp\ncmo/select/motet5\ndump/avs/wave_tet.inp/motet5")))
    H, M = mesh("hex_stack"), mesh("wave_tet")
    look(-.5, -1, .5)
    c = (4.75, .5, 2.4)
    write("hextotet", 980, 420, [(0, 0, 485, 370, "hexes", "%d hexes" % len(H.C), 43, c, solid(H)), (490, 0, 485, 370, "grid2grid / hextotet5", "%d tets" % len(M.C), 43, c, solid(M))], 1)


@fig
def sort():
    run("sort")
    look(*TOP)
    M = mesh("output_sort")

    def draw(p):
        for k, v in enumerate(M.V):
            p.dot(v, YELLOW, 11)
            p.text((v[0], v[1] - .025, 0), k + 1)
    write("sort", 480, 300, [(0, 0, 480, 250, "five vertices", "the numbers are the vertex numbers", 170, (1, .5, 0), draw)], 0)


@fig
def connect():
    run("connect", change=(("define/nx/20", "define/nx/9"), ("define/ny/20", "define/ny/9"), ("define/nz/20", "define/nz/9")))
    look(*VIEW)
    P, M = mesh("output_conn1"), mesh("output_conn2")
    write("connect", 980, 450, [
        (0, 0, 480, 400, "the points", "9 x 9 x 9, in the input file 20 x 20 x 20", 270, MID, points(P.V, DARK, 3)),
        (490, 0, 480, 400, "connect, cut open", "tets", 270, MID, solid(M, BLUE, lambda g: g[1] > .45 or g[2] < .4))], 1)


@fig
def quality():
    look(-.55, -1, .45)
    L = []
    for i, (f, t) in enumerate((("qual1", "hextotet / 5"), ("qual1skew", "the same, skewed"), ("qual2", "hextotet / 6"))):
        run(f)
        M = mesh("output_" + f)
        c = tuple((min(v[k] for v in M.V) + max(v[k] for v in M.V)) / 2 for k in range(3))
        q = [ratio(M.places(k)) for k in range(len(M.C))]
        T = [(t0, M.places(k), heat(q[k])) for k, (t0, _) in enumerate(M.C)]
        L.append((330 * i, 0, 320, 340, t, "%d tets, aspect ratio %.2f to %.2f" % (len(M.C), min(q), max(q)), 175 if i != 1 else 140, c, lambda p, T=T: p.cells(T)))
    write("quality", 980, 390, L, 1)


def ratio(P):
    """the aspect ratio of the command quality: 1 for the regular tet"""
    a, b, c, d = P
    s = md.sub
    V = abs(dot(s(b, a), cross(s(c, a), s(d, a)))) / 6
    n = lambda u: math.sqrt(dot(u, u))
    S = sum(n(cross(s(q, p), s(r, p))) / 2 for p, q, r in ((a, b, c), (a, b, d), (a, c, d), (b, c, d)))
    l, m, k = n(s(b, a)) * n(s(d, c)), n(s(c, a)) * n(s(d, b)), n(s(d, a)) * n(s(c, b))
    R = math.sqrt((l + m + k) * (l + m - k) * (l - m + k) * (-l + m + k)) / (24 * V)
    return 3 * (3 * V / S) / R


def heat(q):
    """orange for 0.35, yellow for 0.7, green for 1"""
    a, b, t = (ORANGE, YELLOW, (q - .35) / .35) if q < .7 else (YELLOW, "#9fd08a", (q - .7) / .3)
    t = max(0, min(1, t))
    return "#" + "".join("%02x" % round(int(a[i:i + 2], 16) * (1 - t) + int(b[i:i + 2], 16) * t) for i in (1, 3, 5))


@fig
def trans():
    run("trans")
    look(*VIEW)
    A, B = mesh("output1"), mesh("output2")

    def draw(M):
        def f(p):
            for a, b in (((0, 0, 0), (3.4, 0, 0)), ((0, 0, 0), (0, 0, 3.3))):
                p.path([a, b], "#9aa7b4", 1.4)
            p.text((3.55, 0, -.03), "x")
            p.text((0, 0, 3.4), "z")
            p.cells([(t, M.places(i), ORANGE if mean(M.places(i))[0] > 1.5 else BLUE) for i, (t, _) in enumerate(M.C)])
        return f
    write("trans", 980, 450, [(0, 0, 480, 400, "two meshes", "the box on the left is smaller: its points are the centers of cells", 95, (1.65, .5, 1.6), draw(A)), (490, 0, 480, 400, "trans", "the left one is moved up by 1, the right one by 2", 95, (1.65, .5, 1.6), draw(B))], 1)


@fig
def pset():
    run("pset", change=(("finish", "dump/avs/pset_mesh.inp/abc\nfinish"),))
    look(*VIEW)
    M = mesh("pset_mesh")
    U = ((0, 0, 0), (1, 1, 1))
    top = [v for v in M.V if v[2] > .99]
    write("pset", 980, 450, [
        (0, 0, 480, 400, "two materials", "%d tets; the plane z = 0.5 is their interface" % len(M.C), 270, MID, solid(M)),
        (490, 0, 480, 400, "pset / p1 / surface / ptop", "the %d vertices on the surface ptop" % len(top), 270, MID, points(M.V, lambda k: RED if M.V[k][2] > .99 else "#7f9bb3", 6, U))], 1)


@fig
def recon2d():
    run("2drecon")
    look(*TOP)
    A, B = mesh("output_2drecon1"), mesh("output_2drecon2")
    write("2d_recon", 980, 390, [(0, 0, 485, 340, "a skewed mesh", "smallest aspect ratio 0.31", 230, (.95, .5, 0), solid(A, ORANGE)), (490, 0, 485, 340, "recon / 1", "the same vertices, smallest aspect ratio 0.88", 230, (.95, .5, 0), solid(B, BLUE))], 1)


@fig
def rmmat():
    run("rmmat")
    look(-.4, -1, 1.1)
    M = [mesh("output_rmmat%d" % k) for k in range(1, 6)]
    c = (.5, .5, .1)
    note = ("one material", "the tets of material 2 have a vertex in the cylinder", "all its vertices, with the tets that use them", "its tets; vertices that others use stay", "its vertices and tets")
    title = ("connect", "setpts, settets", "rmmat / 2 / node", "rmmat / 2 / element", "rmmat / 2 / all")
    P = [(330 * (k % 3), 330 * (k // 3), 320, 270, title[k], note[k], 230, c, colored(M[k])) for k in range(5)]
    write("rmmat", 980, 650, P, 3)


def colored(M):
    """by itetclr; vertices of material 2 as dots"""
    def f(p):
        p.cells(cells(M))
        for v, m in zip(M.V, M.imt):
            if m == 2 and v[2] > .19:
                p.dot(v, RED, 2.6)
    return f


@fig
def rivara():
    run("rivara", change=(("dump/avs/output2.inp", "cmo/delatt/cmo/ietet_aij\ndump/avs/output2.inp/cmo"),))
    look(.55, -1, .55)
    A, B = mesh("output1"), mesh("output2")
    c = (1.5, 1, .5)
    write("rivara", 980, 430, [(0, 0, 485, 380, "the input mesh", "%d tets" % len(A.C), 122, c, solid(A, BLUE)), (490, 0, 485, 380, "negative_aij / rivara", "%d tets" % len(B.C), 122, c, solid(B, BLUE))], 1)


if __name__ == "__main__":
    for f in sys.argv[1:] or FIG:
        FIG[f]()
