#!/usr/bin/env python3
"""check_circumradius.py WORKDIR LOGDIR

Judges  cmo / addatt / mo / circumradius / name  (Python 3, standard
library only).

The reference is exact: the coordinates that LaGriT read are turned into
fractions, and the square of the radius is computed with no round-off.
  triangle  |a|^2 |b|^2 |a - b|^2 / (4 |a x b|^2), a and b two edges
  tet       ||a|^2 b x c + |b|^2 c x a + |c|^2 a x b|^2 / (2 a.(b x c))^2
A cell where the divisor is exactly 0, or smaller than the round-off of
its coordinates can make it, has no circle or sphere: LaGriT gives 1e30.
Cells of other types get 0.

A deck PASSES when LaGriT finished and its header lines hold:
  # compare   : TOL       every value of attribute r in NAME_out.inp is
                          within TOL (relative) of the exact one
  # cells     : tet 7, tri 5   the cells in the file
  # flat      : N         N cells have no circle or sphere
  # scale     : F         the mesh was made F times as large
  # also      : FILE      compare this file too
  # attribute : NAME X    cell attribute NAME is X in every cell
  # output    : TEXT      TEXT is in LaGriT's output
Also, for cr06, the triangles that eltset wrote are those with r > 0.1,
and no vertex of the mesh is inside the sphere of a tet.
Writes LOGDIR/<deck>.check and LOGDIR/summary.html.
"""
import glob
import html
import math
import os
import sys
from fractions import Fraction

HERE = os.path.dirname(os.path.abspath(__file__))
FLAT = 1.0e30
E = html.escape


def number(w):
    """ A number as Fortran writes it: 2.5-120 is 2.5E-120 """
    try:
        return float(w)
    except ValueError:
        k = max(w.rfind("-"), w.rfind("+"))
        return float(w[:k] + "E" + w[k:])


def read_avs(path):
    """ vertices, cells (type, vertices from 0), {attribute: values} """
    lines = open(path).read().split("\n")
    nn, nc, nnd, ncd = (int(x) for x in lines[0].split()[:4])
    points = [tuple(number(x) for x in lines[1 + i].split()[1:4]) for i in range(nn)]
    cells = []
    for i in range(nc):
        w = lines[1 + nn + i].split()
        cells.append((w[2].lower(), [int(x) - 1 for x in w[3:]]))
    k = 1 + nn + nc
    if nnd:
        k += 1 + int(lines[k].split()[0]) + nn
    att = {}
    if ncd:
        n = int(lines[k].split()[0])
        names = [lines[k + 1 + j].split(",")[0].strip() for j in range(n)]
        att = {q: [] for q in names}
        for i in range(nc):
            for q, x in zip(names, lines[k + 1 + n + i].split()[1:]):
                att[q].append(number(x))
    return points, cells, att


def sub(a, b):
    return [x - y for x, y in zip(a, b)]


def dot(a, b):
    return sum(x * y for x, y in zip(a, b))


def cross(a, b):
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]


def root(x):
    """ The square root of a fraction, also a very large or small one """
    if x == 0:
        return 0.0
    shift = 0
    while x > 2 ** 200:
        x, shift = x / 2 ** 200, shift + 100
    while x < Fraction(1, 2 ** 200):
        x, shift = x * 2 ** 200, shift - 100
    return math.ldexp(math.sqrt(x), shift)


def exact(kind, points):
    """ The circumradius; None if there is none. """
    p = [[Fraction(x) for x in q] for q in points]
    tiny = Fraction(1, 10 ** 14)
    a, b = sub(p[1], p[0]), sub(p[2], p[0])
    if kind == "tri":
        n = cross(a, b)
        c = sub(b, a)
        aa, bb, cc = dot(a, a), dot(b, b), dot(c, c)
        two = sorted((aa, bb, cc))[:2]
        if dot(n, n) <= tiny ** 2 * two[0] * two[1]:
            return None
        return root(aa * bb * cc / (4 * dot(n, n)))
    c = sub(p[3], p[0])
    bc, ca, ab = cross(b, c), cross(c, a), cross(a, b)
    six = dot(a, bc)
    aa, bb, cc = dot(a, a), dot(b, b), dot(c, c)
    if six * six <= tiny ** 2 * aa * bb * cc:
        return None
    s = [aa * bc[k] + bb * ca[k] + cc * ab[k] for k in range(3)]
    return root(dot(s, s) / (4 * six * six))


def headers(deck):
    h = {"doc": [], "output": [], "also": []}
    for line in open(deck):
        if not line.startswith("#"):
            break
        b = line[1:].strip()
        k, _, v = b.partition(" : ")
        if k in ("compare", "cells", "flat", "scale", "attribute"):
            h[k] = v.strip()
        elif k in ("output", "also"):
            h[k].append(v)
        elif b and not b.startswith("#") and not b.endswith(".lgi"):
            h["doc"].append(b)
    return h


def count(cells):
    n = {}
    for kind, _ in cells:
        n[kind] = n.get(kind, 0) + 1
    return ", ".join("%s %d" % q for q in sorted(n.items()))


def compare(path, h, bad, rows):
    """ Every value of r (and r2) in a file against the exact one. """
    points, cells, att = read_avs(path)
    tol = float(h["compare"])
    name = os.path.basename(path)
    if h.get("cells") and count(cells) != h["cells"]:
        bad.append("%s: cells are %s, not %s" % (name, count(cells), h["cells"]))
    want = []
    for kind, v in cells:
        want.append(exact(kind, [points[i] for i in v]) if kind in ("tri", "tet") else 0.0)
    nflat = sum(w is None for w in want)
    if nflat != int(h.get("flat", 0)):
        bad.append("%s: %d cells have no circle or sphere, not %s" % (name, nflat, h.get("flat", 0)))
    for a in [q for q in ("r", "r2") if q in att] or ["r"]:
        if a not in att:
            bad.append("%s: no cell attribute %s" % (name, a))
            continue
        worst, where = 0.0, 0
        for i, (x, w) in enumerate(zip(att[a], want)):
            if w is None or w == 0.0:
                ok = x == (FLAT if w is None else 0.0)
                if not ok:
                    bad.append("%s: cell %d (%s): %s is %g, not %g"
                               % (name, i + 1, cells[i][0], a, x, FLAT if w is None else 0))
                continue
            err = abs(x - w) / w
            if not err <= worst:
                worst, where = err, i
        if not worst <= tol:
            bad.append("%s: cell %d: %s is %.15g, exact %.15g"
                       % (name, where + 1, a, att[a][where], want[where]))
        rows.append((name, "%s: %s" % (a, count(cells)),
                     "largest relative difference %.1e (allowed %.0e)" % (worst, tol)))
    return points, cells, att


def check_real_mesh(work, bad, rows):
    """ cr06: eltset, and the empty spheres of a Delaunay mesh """
    _, cells, att = read_avs(os.path.join(work, "cr06_surface_out.inp"))
    want = {i + 1 for i, x in enumerate(att["r"]) if x > 0.1}
    names = glob.glob(os.path.join(work, "cr06_big*"))
    got = set()
    for line in open(names[0]).read().split("\n")[1:] if names else []:
        got |= {int(x) for x in line.split() if x.isdigit()}
    if got != want or not want:
        bad.append("eltset r > 0.1 has %d triangles, not %d" % (len(got), len(want)))
    rows.append(("eltset", "r > 0.1", "%d of %d triangles" % (len(got), len(cells))))
    points, cells, att = read_avs(os.path.join(work, "cr06_tets_out.inp"))
    inside = 0
    for (_, v), r in zip(cells, att["r"]):
        a, b, c = (sub(points[i], points[v[0]]) for i in v[1:])
        bc, ca, ab = cross(b, c), cross(c, a), cross(a, b)
        six = dot(a, bc)
        o = [points[v[0]][k] + (dot(a, a) * bc[k] + dot(b, b) * ca[k] + dot(c, c) * ab[k])
             / (2 * six) for k in range(3)]
        inside += any(math.dist(o, p) < r * (1 - 1e-9) for p in points)
    if inside:
        bad.append("%d tets have a vertex inside the sphere of radius r" % inside)
    rows.append(("Delaunay", "tets", "%d of %d have a vertex inside the sphere of radius r"
                 % (inside, len(cells))))


# ---- pictures ---------------------------------------------------------

def view(p):
    """ Seen at an angle: right, up """
    a, b = math.radians(28.0), math.radians(20.0)
    x = p[0] * math.cos(a) - p[1] * math.sin(a)
    y = p[0] * math.sin(a) + p[1] * math.cos(a)
    return x, p[2] * math.cos(b) + y * math.sin(b)


def tile(kind, pts, r, w=170.0, high=190.0):
    """ One cell with its circle, or the outline of its sphere """
    size = max(max(abs(x) for x in sub(p, pts[0])) for p in pts[1:]) or 1.0
    title = "%s, r = %.4g" % (kind, r)
    if r >= FLAT and size < 1e20:
        title = kind + ", no circle or sphere"
    # relative to the first vertex, about 1 in size
    pts = [[x / size for x in sub(p, pts[0])] for p in pts]
    r, size = r / size, 1.0
    a, b = sub(pts[1], pts[0]), sub(pts[2], pts[0])
    out = ['<svg viewBox="0 0 %g %g" width="%g" style="max-width:100%%;font:11px sans-serif;'
           'background:#fff;border:1px solid #ddd">' % (w, high, w)]
    if kind == "tri" and r < 20 * size:
        # flat, in its own plane
        la = math.sqrt(dot(a, a))
        x = dot(a, b) / la
        flat = [(0.0, 0.0), (la, 0.0), (x, math.sqrt(max(0.0, dot(b, b) - x * x)))]
        center = (la / 2, math.copysign(math.sqrt(max(0.0, r * r - la * la / 4)),
                                        dot(sub(b, a), b)))
    elif kind == "tet" and r < 20 * size:
        c = sub(pts[3], pts[0])
        bc, ca, ab = cross(b, c), cross(c, a), cross(a, b)
        six = dot(a, bc)
        center = view([pts[0][k] + (dot(a, a) * bc[k] + dot(b, b) * ca[k]
                                    + dot(c, c) * ab[k]) / (2 * six) for k in range(3)])
        flat = [view(p) for p in pts]
    else:
        flat, center = [view(p) for p in pts], None
    if center:
        mid, scale = center, (w / 2 - 8) / r
    else:
        mid = tuple(sum(p[k] for p in flat) / len(flat) for k in (0, 1))
        far = max(math.dist(p, mid) for p in flat) or 1.0
        scale = (w / 2 - 16) / far

    def px(p):
        return w / 2 + (p[0] - mid[0]) * scale, 18 + w / 2 - (p[1] - mid[1]) * scale

    if center:
        out.append('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="#eef4fc" stroke="#8fb4e8"/>'
                   % (px(center) + (r * scale,)))
    for i in range(len(flat)):
        for j in range(i):
            out.append('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="#1c1c1c" '
                       'stroke-width="1.3"/>' % (px(flat[i]) + px(flat[j])))
    for p in flat:
        out.append('<circle cx="%.1f" cy="%.1f" r="2.4" fill="#c2410c"/>' % px(p))
    out.append('<text x="5" y="13">%s</text></svg>' % E(title))
    return "".join(out)


def picture_surface(points, cells, r):
    """ The sides of the cube that can be seen, coloured by r """
    w = 420.0
    flat = [view(p) for p in points]
    lo = [min(p[k] for p in flat) for k in (0, 1)]
    hi = [max(p[k] for p in flat) for k in (0, 1)]
    s = (w - 20) / max(hi[0] - lo[0], hi[1] - lo[1])
    top, low = max(r), min(r)
    out = ['<svg viewBox="0 0 %g %g" width="%g" style="max-width:100%%;background:#fff;'
           'border:1px solid #ddd">' % (w, (hi[1] - lo[1]) * s + 20, w)]
    for (_, v), x in zip(cells, r):
        p = [flat[i] for i in v]
        turn = ((p[1][0] - p[0][0]) * (p[2][1] - p[0][1])
                - (p[1][1] - p[0][1]) * (p[2][0] - p[0][0]))
        if turn <= 0:
            continue
        t = math.log(x / low) / math.log(top / low)
        out.append('<path d="M%sZ" fill="rgb(%d,%d,%d)" stroke="#fff" stroke-width=".6"/>' % (
            "L".join("%.1f,%.1f" % (10 + (q[0] - lo[0]) * s, 10 + (hi[1] - q[1]) * s) for q in p),
            225 - 190 * t, 236 - 160 * t, 250 - 90 * t))
    out.append("</svg>")
    return "".join(out) + "<p>Light is small, dark is large: %.3g to %.3g (log scale).</p>" % (low, top)


def main(work, logdir):
    rows, allok = [], True
    for deck in sorted(glob.glob(os.path.join(HERE, "cr[0-9]*.lgi"))):
        name = os.path.basename(deck)[:-4]
        h, bad, info, pic = headers(deck), [], [], ""
        out = os.path.join(work, name + ".out")
        text = open(out, errors="replace").read() if os.path.isfile(out) else ""
        # without the deck's own comments, which LaGriT repeats
        text = "\n".join(q for q in text.split("\n") if not q.startswith("#"))
        if "LaGriT successfully completed" not in text:
            bad.append("LaGriT did not finish")
        for t in h["output"]:
            if t not in text:
                bad.append('not in the output: "%s"' % t)
        first = os.path.join(work, name + "_out.inp")
        try:
            if "compare" in h:
                files = [first] + [os.path.join(work, f) for f in h["also"]]
                for f in files:
                    points, cells, att = compare(f, h, bad, info)
                    if len(cells) < 500 and "r" in att and not h["also"]:
                        pic += "".join(tile(k, [points[i] for i in v], x) for (k, v), x
                                       in list(zip(cells, att["r"]))[:12] if k in ("tri", "tet"))
            if "scale" in h:
                before = read_avs(os.path.join(work, "tri_plain.inp"))[0]
                after = read_avs(first)[0]
                f = float(h["scale"])
                if any(abs(f * x - y) > 1e-12 for p, q in zip(before, after) for x, y in zip(p, q)):
                    bad.append("the mesh is not %g times as large" % f)
            if "attribute" in h:
                q, x = h["attribute"].split()
                att = read_avs(first)[2]
                if set(att.get(q, [])) != {float(x)}:
                    bad.append("cell attribute %s is not %s everywhere" % (q, x))
                info.append((os.path.basename(first), q, "%s in every cell" % x))
            if name.startswith("cr06"):
                points, cells, att = read_avs(first)
                pic += picture_surface(points, cells, att["r"])
                check_real_mesh(work, bad, info)
        except (OSError, ValueError, IndexError, KeyError) as ex:
            bad.append("cannot judge: %s %s" % (type(ex).__name__, ex))
        res = "FAIL" if bad else "PASS"
        allok &= not bad
        with open(os.path.join(logdir, name + ".check"), "w") as fp:
            fp.write("result %s\n" % res + "".join("fail %s\n" % b for b in bad))
        print("  %-4s  %s%s" % (res, name, "  " + "; ".join(bad[:3]) if bad else ""))
        rows.append((name, res, " ".join(h["doc"]), bad, info, pic, open(deck).read()))
    page = ["""<!doctype html><html><head><meta charset="utf-8"><title>test_circumradius</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1150px;color:#1f2328}
p{max-width:85ch;font-size:14px}table{border-collapse:collapse;font-size:13px}td,th{border-bottom:1px solid #d0d7de;
padding:4px 8px;text-align:left;vertical-align:top}th{background:#f6f8fa}.PASS{color:#1a7f37;font-weight:600}
.FAIL{color:#cf222e;font-weight:600}.tiles{display:flex;flex-wrap:wrap;gap:6px;margin:8px 0}
pre{background:#f6f8fa;padding:8px;font-size:12px}h2{font-size:17px;margin-top:28px}</style></head><body>
<p><a href="../../summary.html">&larr; all suites (top-level summary)</a></p>
<h1 style="font-size:20px">cmo / addatt / circumradius</h1>
<p><b>What it does:</b> each deck reads triangles or tets, asks LaGriT for the radius of the circle or sphere through the
vertices of each one, and compares every value with one computed in exact arithmetic (fractions, no round-off) from the
same coordinates. The decks cover thin and inverted cells, large (UTM) coordinates, cells of zero area or volume, cells of
other types, a real mesh, and wrong commands.</p>
<p><b>The pictures</b> show the first cells of a deck with the radius that LaGriT gave. A triangle is drawn in its own plane
with its circle. A tet is drawn at an angle with the outline of its sphere, so its vertices are on the sphere but not
always on the outline. The circle is left out where it is much larger than the cell.</p>
<table><tr><th>deck</th><th>result</th><th>what it does</th></tr>"""]
    for name, res, doc, *_ in rows:
        page.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%s</td></tr>'
                    % (name, name, res, res, E(doc)))
    page.append("</table>")
    for name, res, doc, bad, info, pic, deck in rows:
        page.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p>' % (name, name, res, res, E(doc)))
        page += ['<div class="FAIL">%s</div>' % E(b) for b in bad[:20]]
        page.append("<table>" + "".join("<tr>" + "".join("<td>%s</td>" % E(c) for c in q) + "</tr>"
                                        for q in info) + "</table>")
        page.append('<div class="tiles">%s</div>' % pic)
        page.append("<details><summary>%s.lgi</summary><pre>%s</pre></details>" % (name, E(deck)))
    page.append("</body></html>")
    with open(os.path.join(logdir, "summary.html"), "w") as fp:
        fp.write("\n".join(page) + "\n")
    n = sum(q[1] == "PASS" for q in rows)
    print("\npassed %d   failed %d" % (n, len(rows) - n))
    return 0 if allok else 1


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
