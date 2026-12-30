#!/usr/bin/env python3
"""check_stl.py WORKDIR LOGDIR     judges test_stl

Reads the STL files word by word after the rules of the format (3D
Systems, StereoLithography Interface Specification; Burns, Automated
Fabrication, 1993), and compares them with the AVS file of the same mesh.
Python 3, standard library only.
"""
import html
import math
import os
import re
import sys

E = html.escape


def sub(a, b): return [x - y for x, y in zip(a, b)]
def cross(a, b): return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]
def dot(a, b): return sum(x * y for x, y in zip(a, b))
def unit(a): return [x / math.sqrt(dot(a, a)) for x in a]


# ------------------------------------------------------------ the format
NUMBER = re.compile(r"-?\d(\.\d+)?[eE][+-]\d\d\d?$|-?\d+(\.\d*)?$")


class Stl:
    """facets: [normal, three vertices]; bad: what is against the rules"""

    def __init__(self, fn):
        t = open(fn, newline="").read()
        self.bad, self.facets = [], []
        if not t.startswith("solid "):
            self.bad.append("does not start with solid")
        if "\t" in t:
            self.bad.append("has tabs")
        L = [s for s in t.split("\n") if s.strip()]
        self.name = L[0].split()[1:]
        if L[0] != L[0].rstrip() or L[-1] != "endsolid " + " ".join(self.name) or len(self.name) != 1:
            self.bad.append("first and last line: %r %r" % (L[0], L[-1]))
        rows = [s.split() for s in L[1:-1]]
        if len(rows) % 7:
            self.bad.append("%d lines, not 7 for each facet" % len(rows))
        for i in range(0, len(rows) - 6, 7):
            r = rows[i:i + 7]
            if ([r[0][:2], r[1], r[5], r[6]] != [["facet", "normal"], ["outer", "loop"], ["endloop"], ["endfacet"]]
                    or [x[0] for x in r[2:5]] != ["vertex"] * 3 or [len(x) for x in r[2:5]] != [4] * 3 or len(r[0]) != 5):
                self.bad.append("facet %d is not facet normal, outer loop, 3 vertices, endloop, endfacet" % (i // 7 + 1))
                break
            w = r[0][2:] + r[2][1:] + r[3][1:] + r[4][1:]
            if not all(map(NUMBER.match, w)):
                self.bad.append("no number: " + " ".join(x for x in w if not NUMBER.match(x))[:60])
                break
            v = [float(x) for x in w]
            self.facets.append((v[:3], [tuple(v[k:k + 3]) for k in (3, 6, 9)]))

    def edges(self):
        """edges with another number of triangles than one each way"""
        n = {}
        for _, p in self.facets:
            for i in range(3):
                n[p[i], p[(i + 1) % 3]] = n.get((p[i], p[(i + 1) % 3]), 0) + 1
        return sum(1 for (a, b), k in n.items() if k != 1 or n.get((b, a), 0) != 1)

    def volume(self):
        o = self.facets[0][1][0]
        return sum(dot(sub(a, o), cross(sub(b, o), sub(c, o))) for _, (a, b, c) in self.facets) / 6

    def normals(self):
        """largest difference between a normal and the one of the vertices"""
        d = 0
        for n, (a, b, c) in self.facets:
            if any(n):
                # at the corner opposite to the longest edge
                k = max(((math.dist(q, s), p, q, s) for p, q, s in ((a, b, c), (b, c, a), (c, a, b))), key=lambda x: x[0])
                w = cross(unit(sub(k[2], k[1])), unit(sub(k[3], k[1])))
                d = max(d, max(abs(x - y) for x, y in zip(n, unit(w))))
        return d


def avs(fn):
    """the triangles of an AVS file: their three places"""
    L = open(fn).read().split("\n")
    n, m = [int(v) for v in L[0].split()[:2]]
    V = [tuple(float(x) for x in s.split()[1:4]) for s in L[1:n + 1]]
    return [[V[int(k) - 1] for k in s.split()[3:]] for s in L[n + 1:n + m + 1]]


def near(p, q, eps=1e-12):
    return all(abs(x - y) <= eps * max(abs(x), abs(y)) for a, b in zip(p, q) for x, y in zip(a, b))


# ------------------------------------------------------------ pictures
def picture(title, F, w=250, h=225):
    """from the right, the front and above. blue: the normal points to the
    viewer; orange: away from him"""
    a, b = math.radians(60), math.radians(22)
    big = [max(abs(p[k]) for _, t in F for p in t) or 1 for k in range(3)]
    s = [1 / x if max(big) / min(big) > 1e3 else 1 / max(big) for x in big]
    X = lambda p: p[0] * s[0] * math.cos(a) + p[1] * s[1] * math.sin(a)
    Y = lambda p: p[2] * s[2] * math.cos(b) + (p[1] * s[1] * math.cos(a) - p[0] * s[0] * math.sin(a)) * math.sin(b)
    Z = lambda p: p[2] * s[2] * math.sin(b) + (p[0] * s[0] * math.sin(a) - p[1] * s[1] * math.cos(a)) * math.cos(b)
    P = [p for _, t in F for p in t]
    xs, ys = [X(p) for p in P], [Y(p) for p in P]
    k = min((w - 24) / (max(xs) - min(xs) + 1e-9), (h - 44) / (max(ys) - min(ys) + 1e-9))
    x0, y0 = (max(xs) + min(xs)) / 2, (max(ys) + min(ys)) / 2
    at = lambda p: (w / 2 + k * (X(p) - x0), h / 2 + 8 - k * (Y(p) - y0))
    o = []
    for n, t in F:
        q = [at(p) for p in t]
        up = (q[1][0] - q[0][0]) * (q[2][1] - q[0][1]) - (q[2][0] - q[0][0]) * (q[1][1] - q[0][1]) < 0
        o.append((sum(map(Z, t)), '<polygon points="%s" fill="%s" fill-opacity=".93" stroke="#33485c" stroke-width=".6"/>'
                  % (" ".join("%.1f,%.1f" % p for p in q), "#9cc3e6" if up else "#f6b26b")))
    return ('<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="12">'
            '<text x="8" y="14">%s</text>%s</svg>' % (w, h, E(title), "".join(s for _, s in sorted(o))))


# ------------------------------------------------------------ the decks
class Result:
    def __init__(self, work, name, text):
        self.work, self.name, self.text = work, name, text
        self.rows, self.fails, self.pics = [], [], []

    def test(self, what, ok, note=""):
        self.rows.append((what, note, ok))
        if not ok:
            self.fails.append("%s: %s" % (what, note))

    def path(self, f):
        return os.path.join(self.work, f)

    def said(self, w):
        self.test("message: " + w, self.text.count(w + "\n") + self.text.count(w + " ") > 0)

    def warnings(self, n):
        k = len(re.findall(r"^ *WARNING: dump / stl", self.text, re.M))
        self.test("number of WARNINGs of dump / stl", k == n, "%d, should be %d" % (k, n))

    def stl(self, f, title=None, mesh=None, left=0):
        S = Stl(self.path(f + ".stl"))
        self.test(f + ".stl follows the rules of the format", not S.bad, "; ".join(S.bad[:3]))
        self.test(f + ": normals are unit vectors by the right-hand rule", S.normals() < 1e-9, "difference %.1e" % S.normals())
        if mesh:
            T = [t for t in avs(self.path(mesh + ".inp")) if len(set(t)) == 3 or not left]
            self.test(f + ": the triangles of the mesh object", len(T) == len(S.facets) and all(near(a, b[1]) for a, b in zip(T, S.facets)),
                      "%d, should be %d" % (len(S.facets), len(T)))
        if title:
            self.pics.append(picture(title, S.facets))
        return S


def st01(r):
    for f, t, v in (("box", "a box", 3), ("ball", "a ball", None), ("hole", "a box with a hole in it", 125 - 1)):
        S = r.stl("st01_" + f, t, "st01_" + f)
        r.test(f + ": closed, each edge once in each direction", S.edges() == 0, "%d edges are not" % S.edges())
        V = S.volume()
        r.test(f + ": the volume, positive if the normals point out", abs(V - v) < 1e-9 if v else 1 < V < 4.19, "%.6f" % V)
    b = open(r.path("st01_box.stl")).read()
    for f in ("short.stl", "upper.STL", "old.stl", "current.stl"):
        r.test("st01_%s is the same file" % f, open(r.path("st01_" + f)).read() == b)
    r.warnings(0)


def st02(r):
    S = r.stl("st02_open", "open at the top", "st02_open")
    r.said("the surface is not closed, edges with one triangle: %d" % S.edges())
    S = r.stl("st02_inward", "normals point inwards", "st02_inward")
    r.test("inward: volume", abs(S.volume() + 3) < 1e-9, "%.6f" % S.volume())
    r.said("the normals point into the solid, see geniee / 2dnormal")
    r.stl("st02_turned", "one triangle is turned")
    r.said("edges between triangles with opposite normals: 3")
    r.stl("st02_three", "three triangles at an edge")
    r.said("triangle edges where more than two triangles meet: 3")
    r.warnings(5)


def st03(r):
    S = r.stl("st03_same", "triangles with two equal vertices", "st03_same", left=1)
    k = len(avs(r.path("st03_same.inp"))) - len(S.facets)
    r.said("triangles with two vertices at one place, left out: %d" % k)
    r.test("same: still closed without them", k > 0 and S.edges() == 0, "%d edges are not, %d left out" % (S.edges(), k))
    S = r.stl("st03_line", "a triangle without area")
    r.said("triangles without area, their normal is 0 0 0: 1")
    r.test("line: closed, one normal is 0 0 0", S.edges() == 0 and sum(not any(n) for n, _ in S.facets) == 1)
    r.stl("st03_sizes", "1e-20, 1e15, 1e-8", "st03_sizes")
    r.warnings(2)


def st04(r):
    for w in ("ERROR: dump / stl: cells that are not triangles (quads: see hextotet): 52", "ERROR: dump / stl: STL is for triangles only, see extract / surfmesh",
              "ERROR: dump / stl: cells that are not triangles (quads: see hextotet): 1", "ERROR: dump / stl: no mesh object mo_zzz",
              "ERROR: dump / stl: the mesh object has no triangles", "ERROR: dump / stl: ndimensions_geom is not 3, STL needs x, y and z",
              "ERROR: dump / stl: corners without a number, or with one too large: 3", "ERROR: dump / stl: all triangles have two vertices at one place",
              "ERROR: dump / stl: nothing can follow the name of the mesh object", "ERROR: dump / stl: no file name"):
        r.said(w)
    n = r.text.count("ERROR: dump / stl: ")
    r.test("an ERROR for each of the 14 commands", n == 14, "%d" % n)
    n = len(re.findall(r"^error in command : dump/stl", r.text, re.M))
    r.test("each stops as a command with an error", n == 14, "%d" % n)
    f = sorted(x for x in os.listdir(r.work) if x.startswith("st04") and x.lower().endswith(".stl") or x.startswith("-def-"))
    r.test("no file is made but that of the good command", f == ["st04_good.stl"], " ".join(f))
    r.stl("st04_good")


CHECK = {f.__name__: f for f in (st01, st02, st03, st04)}


def doc(deck):
    L = [s.strip("# \n") for s in open(deck) if s.startswith("#")]
    return " ".join(s for s in L[1:] if s and not s.endswith(".lgi"))


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"st\d\d_.*\.lgi$", f)):
        name = fn[:-4]
        text = open(os.path.join(work, name + ".out"), errors="replace").read()
        r = Result(work, name, text)
        if "LaGriT successfully completed" not in text:
            r.fails.append("LaGriT did not finish")
        try:
            CHECK[name[:4]](r)
        except (OSError, KeyError, ValueError, IndexError, ZeroDivisionError) as e:
            r.fails.append("cannot judge: %s %s" % (type(e).__name__, e))
        r.doc, r.result = doc(os.path.join(work, fn)), "FAIL" if r.fails else "PASS"
        res.append(r)
        print("  %-4s  %s%s" % (r.result, name, ("  " + "; ".join(r.fails[:2]))[:200] if r.fails else ""))
        with open(os.path.join(logdir, name + ".check"), "w") as f:
            f.write("result %s\n" % r.result)
            f.writelines("%s\n" % " | ".join(map(str, x)) for x in r.rows)
            f.writelines("fail %s\n" % x for x in r.fails)
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (r.name, r.result) for r in res)
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_stl</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_stl</h1>
<p><b>What it does:</b> writes surfaces with <code>dump / stl</code>. Python reads each file by the rules of the STL format, and compares it with
the mesh object: the same triangles, unit normals by the right-hand rule, a closed surface, a positive volume. Surfaces that are not the outside
of a solid must give a WARNING, input that STL can not hold an ERROR and no file. The pictures are drawn from the STL files; triangles are blue
if their normal points to you, orange if it points away.</p><table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
    for r in res:
        o.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%d</td><td>%s</td></tr>'
                 % (r.name, r.name, r.result, r.result, len(r.rows), E("; ".join(r.fails[:3]))[:300] or "-"))
    o.append("</table>")
    for r in res:
        o.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p><div class="row">%s</div><table><tr><th>must be true</th><th></th><th>result</th></tr>'
                 % (r.name, r.name, r.result, r.result, E(r.doc), "".join(r.pics)))
        o += ['<tr><td>%s</td><td>%s</td><td class="%s">%s</td></tr>' % (E(a), E(b), "PASS" if k else "FAIL", "yes" if k else "no") for a, b, k in r.rows]
        o.append("</table>")
    npass = sum(r.result == "PASS" for r in res)
    with open(os.path.join(logdir, "summary.html"), "w") as f:
        f.write("\n".join(o) + "</body></html>\n")
    print("\npassed %d   failed %d" % (npass, len(res) - npass))
    return 0 if npass == len(res) and res else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1], sys.argv[2]))
