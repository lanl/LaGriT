#!/usr/bin/env python3
"""check_dump_vtu.py WORKDIR LOGDIR

Judges the .vtu files the decks vt*.lgi write (Python 3, standard
library only). The files are read by vtu_read.py of
test_cv_dual_paraview, written from VTK's file format. What to check is
in the header lines of each deck, "# check: WHAT FILE ...":

  same F.vtu F.inp       the mesh in F.vtu is the one dump / avs wrote
                         in F.inp: the same coordinates (exactly), cells
                         (type, vertices, itetclr) and attributes (name,
                         integer or real, values)
  equal A.vtu B.vtu      two files (binary, ascii) hold the same arrays
                         with exactly the same values
  bytes A.vtu B.vtu      two files are the same byte for byte
  format F.vtu WHAT      binary or ascii
  cells F.vtu TYPE N     N cells, all of this type
  size F.vtu S [evol]    the cells' areas or volumes, computed from the
                         file with VTK's vertex order, are all positive
                         and add up to S; with evol: each is also the
                         value of the attribute evol (LaGriT's volume)
  arrays F.vtu WHERE A,B,...   the arrays of WHERE (vertex or cell) are
                         exactly these, in this order
  count F.vtu WHERE N    there are N arrays
  array F.vtu WHERE NAME TYPE NCOMP VALUE    its VTK type and values per
                         item; VALUE is one number (every value), or
                         count (1, 2, 3, ...), x (the x coordinates),
                         point (the coordinates), areavector (half the
                         cross product of each triangle's edges)
  list F.vtu WHERE NAME v1 v2 ...          its values, exactly
  list_unique F.vtu WHERE NAME v1 v2 ...   the different values in it
  text "..."             LaGriT's output has this text
  nofile F ...           these files were not written

LaGriT must also finish every deck. The picture of each deck is drawn
from its first .vtu file alone. Writes LOGDIR/<deck>.check,
LOGDIR/table.txt and LOGDIR/summary.html.
"""
import glob
import html
import os
import re
import shlex
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "test_cv_dual_paraview"))
sys.path.insert(0, os.path.join(HERE, "..", "test_lagrit_upstream"))
from vtu_read import read_vtu, sub, cross, dot
try:
    import draw_meshes
except Exception:
    draw_meshes = None
E = html.escape

# VTK's cell types and their AVS names
VTK = {1: "pt", 3: "line", 5: "tri", 9: "quad", 10: "tet", 14: "pyr",
       13: "prism", 12: "hex"}
# where the vertices of a cell in LaGriT's (and VTK's) order stand in an
# AVS file: AVS position j holds LaGriT vertex AVS[type][j] (0-based;
# docs/pages/docs/read_avs.md)
AVS = {"pt": [0], "line": [0, 1], "tri": [0, 1, 2], "quad": [0, 1, 2, 3],
       "tet": [0, 1, 3, 2], "pyr": [4, 0, 1, 2, 3],
       "prism": [3, 4, 5, 0, 1, 2], "hex": [4, 5, 6, 7, 0, 1, 2, 3]}
# the faces of VTK's 3D cells, each counterclockwise seen from outside
FACES = {"tet": [(0, 1, 3), (1, 2, 3), (2, 0, 3), (0, 2, 1)],
         "pyr": [(0, 3, 2, 1), (0, 1, 4), (1, 2, 4), (2, 3, 4), (3, 0, 4)],
         "prism": [(0, 2, 1), (3, 4, 5), (0, 1, 4, 3), (1, 2, 5, 4),
                   (2, 0, 3, 5)],
         "hex": [(0, 4, 7, 3), (1, 2, 6, 5), (0, 1, 5, 4), (3, 7, 6, 2),
                 (0, 3, 2, 1), (4, 5, 6, 7)]}


class Bad(Exception):
    """a check that failed, with the reason"""


def need(ok, why):
    if not ok:
        raise Bad(why)


def load(path):
    """read_vtu's grid, and what it leaves out: g.binary, g.head (where
    and name -> VTK type and values per item), g.pnames, g.cnames (the
    arrays in the order of the file)"""
    need(os.path.isfile(path), "no file " + os.path.basename(path))
    g = read_vtu(path)
    raw = open(path, "rb").read()
    k = raw.find(b"<AppendedData")
    g.binary = k >= 0
    text = raw[:k if k >= 0 else len(raw)].decode()
    g.head, g.pnames, g.cnames = {}, [], []
    for where, tag, names in (("vertex", "PointData", g.pnames),
                              ("cell", "CellData", g.cnames)):
        part = text[text.index("<%s>" % tag):text.index("</%s>" % tag)]
        for m in re.finditer(r"<DataArray([^>]*)>", part):
            at = dict(re.findall(r'(\w+)="([^"]*)"', m.group(1)))
            names.append(at["Name"])
            g.head[where, at["Name"]] = (at["type"], int(at.get("NumberOfComponents", 1)))
    np, nc = [int(x) for x in re.search(
        r'NumberOfPoints="(\d+)" NumberOfCells="(\d+)"', text).groups()]
    need(np == len(g.points) and nc == len(g.cells) == len(g.types),
         "the numbers of points or cells do not agree")
    for where, n, data in (("vertex", np, g.pdata), ("cell", nc, g.cdata)):
        for name, v in data.items():
            need(len(v) == n * g.head[where, name][1],
                 "%s has %d values" % (name, len(v)))
    return g


def read_inp(path):
    """an AVS file: vertices, cells [(material, type, vertices)], vertex
    and cell attributes [(name, is real, values)]"""
    need(os.path.isfile(path), "no file " + os.path.basename(path))
    L = open(path).read().split("\n")
    nn, nc, nva, nca = [int(x) for x in L[0].split()[:4]]
    V = [tuple(float(x) for x in l.split()[1:4]) for l in L[1:nn + 1]]
    C = []
    for l in L[nn + 1:nn + nc + 1]:
        w = l.split()
        C.append((int(w[1]), w[2], [int(x) for x in w[3:]]))
    k = nn + nc + 1
    out = []
    for nat, n in ((nva, nn), (nca, nc)):
        atts = []
        if nat:
            names = [[x.strip() for x in l.split(",")] for l in L[k + 1:k + 1 + nat]]
            rows = [l.split()[1:] for l in L[k + 1 + nat:k + 1 + nat + n]]
            for i, (name, typ) in enumerate(names):
                real = typ == "real"
                atts.append((name, real, [float(r[i]) if real else int(r[i]) for r in rows]))
            k += 1 + nat + n
        out.append(atts)
    return V, C, out[0], out[1]


def same(g, path):
    """the grid g against the AVS file"""
    V, C, va, ca = read_inp(path)
    need(g.points == V, "coordinates differ")
    need(g.pdata.get("vertex") == list(range(1, len(V) + 1)), "vertex is not 1, 2, 3, ...")
    if not C:                               # vertices only: point cells
        need(g.types == [1] * len(V) and g.cells == [[i] for i in range(len(V))],
             "not one point cell per vertex")
        return
    need(len(g.cells) == len(C), "%d cells, not %d" % (len(g.cells), len(C)))
    need(g.cdata.get("cell") == list(range(1, len(C) + 1)), "cell is not 1, 2, 3, ...")
    for i, (mat, typ, c) in enumerate(C):
        need(VTK.get(g.types[i]) == typ, "cell %d: type %d, not %s" % (i + 1, g.types[i], typ))
        need([g.cells[i][k] + 1 for k in AVS[typ]] == c, "cell %d: other vertices" % (i + 1))
        need(g.cdata["itetclr"][i] == mat, "cell %d: other itetclr" % (i + 1))
    for where, atts, data in (("vertex", va, g.pdata), ("cell", ca, g.cdata)):
        for name, real, v in atts:
            need(name in data, "no %s attribute %s" % (where, name))
            need((g.head[where, name][0] == "Float64") == real, name + ": real or integer?")
            need(data[name] == v, name + ": other values")


def sizes(g):
    """the length, area (along +z) or volume of every cell"""
    out = []
    for t, c in zip(g.types, g.cells):
        p = [sub(g.points[i], g.points[c[0]]) for i in c]
        typ = VTK[t]
        if typ in ("tri", "quad"):
            out.append(sum(cross(p[k], p[k + 1])[2] for k in range(1, len(p) - 1)) / 2)
        else:                               # each face from its center
            v = 0.0
            for f in FACES[typ]:
                m = [sum(p[k][x] for k in f) / len(f) for x in range(3)]
                for a, b in zip(f, f[1:] + f[:1]):
                    v += dot(m, cross(p[a], p[b])) / 6
            out.append(v)
    return out


def one_check(w, work, text):
    """one check line, its words w; raises Bad"""
    what = w[0]
    path = [os.path.join(work, x) for x in w]
    if what == "text":
        need(w[1] in text, 'LaGriT did not say "%s"' % w[1])
        return
    if what == "nofile":
        for x, p in zip(w[1:], path[1:]):
            need(not os.path.exists(p), x + " was written")
        return
    g = load(path[1])
    if what == "same":
        same(g, path[2])
    elif what == "equal":
        h = load(path[2])
        need(g.binary and not h.binary, "not a binary and an ascii file")
        for k in ("points", "cells", "types", "pdata", "cdata", "head", "pnames", "cnames"):
            need(getattr(g, k) == getattr(h, k), k + " differ")
    elif what == "bytes":
        need(open(path[1], "rb").read() == open(path[2], "rb").read(), "the files differ")
    elif what == "format":
        need(g.binary == (w[2] == "binary"), "not " + w[2])
    elif what == "cells":
        need([VTK[t] for t in g.types] == [w[2]] * int(w[3]),
             "%d cells of types %s" % (len(g.types), sorted(set(g.types))))
    elif what == "size":
        s = sizes(g)
        need(min(s) > 0, "a cell of negative size")
        need(abs(sum(s) - float(w[2])) < 1e-12 * float(w[2]), "together %r" % sum(s))
        if len(w) > 3:
            need(all(abs(a - b) < 1e-12 for a, b in zip(s, g.cdata[w[3]])), "not equal to " + w[3])
    else:
        where, names = w[2], g.pnames if w[2] == "vertex" else g.cnames
        data = g.pdata if where == "vertex" else g.cdata
        if what == "arrays":
            need(names == w[3].split(","), "they are " + ",".join(names))
        elif what == "count":
            need(len(names) == int(w[3]), "%d arrays" % len(names))
        elif what == "list":
            need(data.get(w[3]) == [float(x) for x in w[4:]], "values %s" % data.get(w[3]))
        elif what == "list_unique":
            need(sorted(set(data.get(w[3], []))) == [float(x) for x in w[4:]], "other values")
        elif what == "array":
            name, typ, ncomp, val = w[3:7]
            need(name in data, "there is none")
            need(g.head[where, name] == (typ, int(ncomp)), "it is %s, %d" % g.head[where, name])
            v = data[name]
            if val == "count":
                r = list(range(1, len(v) + 1))
            elif val == "x":
                r = [p[0] for p in g.points]
            elif val == "point":
                r = [x for p in g.points for x in p]
            elif val == "areavector":
                r = []
                for c in g.cells:
                    a, b, d = [g.points[i] for i in c]
                    r += [x / 2 for x in cross(sub(b, a), sub(d, a))]
                need(len(r) == len(v) and all(abs(x - y) < 1e-14 for x, y in zip(r, v)),
                     "other values")
                r = v
            else:
                r = [float(val)] * len(v)
            need(v == r, "values %s ..." % v[:3])
        else:
            raise SystemExit("unknown check: " + " ".join(w))


def picture(g, tmp, svg, title, color):
    """draws the grid g: written as an AVS file for draw_meshes"""
    with open(tmp, "w") as f:
        mesh = any(t != 1 for t in g.types)
        atts = [n for n in g.cnames if mesh and g.head["cell", n][1] == 1][:20]
        f.write("%d %d 0 %d 0\n" % (len(g.points), len(g.cells) if mesh else 0, len(atts)))
        for i, p in enumerate(g.points):
            f.write("%d %r %r %r\n" % ((i + 1,) + p))
        if mesh:
            for i, (t, c) in enumerate(zip(g.types, g.cells)):
                f.write("%d %d %s %s\n" % (i + 1, g.cdata["itetclr"][i], VTK[t],
                                           " ".join(str(c[k] + 1) for k in AVS[VTK[t]])))
            f.write("%d%s\n" % (len(atts), " 1" * len(atts)))
            for n in atts:
                f.write("%s, %s\n" % (n, "real" if g.head["cell", n][0] == "Float64"
                                      else "integer"))
            for i in range(len(g.cells)):
                f.write("%d %s\n" % (i + 1, " ".join(repr(g.cdata[n][i]) for n in atts)))
    draw_meshes.draw(tmp, svg, title, color=color)


def deck_text(deck):
    """the deck's description, and its check lines"""
    about, checks = [], []
    for l in open(deck).read().split("\n")[3:]:
        if not l.startswith("#") or l.startswith("####"):
            break
        if l.startswith("# check:"):
            checks.append(l[8:].strip())
        else:
            about.append(l[1:].strip())
    return " ".join(x for x in about if x), checks


def main(work, logdir):
    rows, ok_all = [], True
    for deck in sorted(glob.glob(os.path.join(HERE, "vt[0-9]*.lgi"))):
        d = os.path.basename(deck)[:-4]
        about, checks = deck_text(deck)
        out = os.path.join(work, d + ".out")
        text = open(out, errors="replace").read() if os.path.isfile(out) else ""
        # without the deck's own comments, which LaGriT repeats
        text = "\n".join(l for l in text.split("\n") if not l.startswith("#"))
        done = []
        if "LaGriT successfully completed" not in text:
            done.append(("LaGriT finishes the deck", "it did not"))
        # LaGriT breaks long lines: compare with single blanks
        flat = " ".join(text.split())
        for c in checks:
            try:
                one_check(shlex.split(c), work, flat)
                done.append((c, ""))
            except Bad as e:
                done.append((c, str(e)))
            except (ValueError, KeyError, IndexError, AttributeError) as e:
                done.append((c, "cannot read it: %s: %s" % (type(e).__name__, e)))
        fails = [x for x in done if x[1]]
        pic = ""
        vtu = [w for c in checks for w in shlex.split(c)[1:2] if w.endswith(".vtu")
               and os.path.isfile(os.path.join(work, w))]
        if draw_meshes is not None and vtu:
            svg = d + ".svg"
            try:
                g = load(os.path.join(work, vtu[0]))
                picture(g, os.path.join(logdir, d + "_picture.inp"), os.path.join(logdir, svg),
                        "%s: %s" % (d, vtu[0]), "cell:case" if "case" in g.cnames else "mat")
                pic = '<a href="%s"><img src="%s" width="300"></a>' % (svg, svg)
            except Exception as e:
                pic = "(no picture: %s)" % E(str(e))
        res = "FAIL" if fails else "PASS"
        ok_all &= not fails
        with open(os.path.join(logdir, d + ".check"), "w") as f:
            f.write("result %s\n" % res)
            f.writelines("%s %s%s\n" % ("fail" if why else "ok", c, ": " + why if why else "")
                         for c, why in done)
        rows.append((d, res, done, pic, about))
        print("  %-4s  %-18s %2d checks%s" % (res, d, len(done), "".join(
            "\n        %s: %s" % x for x in fails[:4])))
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (r[0], r[1]) for r in rows)
    write_page(rows, logdir)
    n = sum(r[1] == "PASS" for r in rows)
    print("\npassed %d   failed %d" % (n, len(rows) - n))
    return 0 if ok_all else 1


def write_page(rows, logdir):
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>dump / vtu</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px}td,th{border-bottom:1px solid #d0d7de;
padding:3px 6px;text-align:left;vertical-align:top}th{background:#f6f8fa}.PASS{color:#1a7f37;font-weight:600}
.FAIL{color:#cf222e;font-weight:600}summary{cursor:pointer}code{font-size:11px}</style></head><body>
<p style="margin:0 0 8px;font-size:13px"><a href="../../summary.html">&larr; all suites (top-level summary)</a></p>
<h1 style="font-size:20px">dump / vtu: files for ParaView</h1>
<p><b>What it does:</b> each deck writes a mesh with dump / vtu. The checker reads the .vtu file by itself and compares it
with the same mesh from dump / avs: every coordinate exactly, every cell and every attribute. It also computes the
cells' volumes from the file, with VTK's order of the vertices: a cell written in a wrong order has a negative volume.
Each picture is drawn from the .vtu file alone, colored by material.</p>
<p>To look at every cell type at once in ParaView, open <code>test_dump_vtu/work/gallery.vtu</code> (deck vt17_gallery) and
color by <code>case</code>.</p>
<table><tr><th>deck</th><th>result</th><th>checks</th><th>the mesh in the .vtu</th></tr>"""]
    for d, r, done, pic, about in rows:
        bad = "".join('<div class="FAIL">%s: %s</div>' % (E(c), E(why)) for c, why in done if why)
        good = "".join("<div>%s</div>" % E(c) for c, why in done if not why)
        o.append('<tr><td>%s<details><summary>What it does</summary>%s</details></td><td class="%s">%s</td>'
                 '<td>%s<details><summary>%d passed</summary><code>%s</code></details></td><td>%s</td></tr>'
                 % (E(d), E(about), r, r, bad, sum(not w for c, w in done), good, pic))
    o.append("</table></body></html>")
    open(os.path.join(logdir, "summary.html"), "w").write("\n".join(o) + "\n")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
