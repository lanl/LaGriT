#!/usr/bin/env python3
"""check_extract.py WORKDIR LOGDIR

Judges test_extract (Python 3, standard library only). The decks write
their surfaces with dump / avs. For every surface:

  area      the sum over its cells, against the exact area (a plane cut
            to the cube, a side of a box), within 1e-9; for a sphere
            within 6 percent
  holes     edges of only one cell; allowed on a side of the cube only,
            and not at all for a closed surface
  crowded   edges of more than two cells
  turned    cells whose normal (right-hand rule) points the wrong way;
            for a rough field, edges that both their cells go along in
            the same direction
  off       vertices that are not on the plane, or where the field is not
            the value of the surface, within 1e-9
  double    vertices at the same place

All of the last five must be 0. Writes LOGDIR/<deck>.check,
LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import math
import os
import re
import sys

E = html.escape
TYPES = ("hex", "tet", "prism", "pyr", "mix")
HALF = 0.5


# ------------------------------------------------------------ reading
class Mesh:
    """an AVS file: V vertices, C cells (type, vertices from 0), mat their
    materials, and the
    attributes by name: node[name], cell[name] (lists of numbers)"""

    def __init__(self, fn):
        L = open(fn).read().split("\n")
        nn, nc, nnd, ncd = [int(x) for x in L[0].split()[:4]]
        self.V = [tuple(float(x) for x in l.split()[1:4]) for l in L[1:nn + 1]]
        self.C, self.mat = [], []
        for l in L[nn + 1:nn + nc + 1]:
            w = l.split()
            self.C.append((w[2], [int(i) - 1 for i in w[3:]]))
            self.mat.append(int(w[1]))
        k = nn + nc + 1
        self.node, k = self.block(L, k, nn) if nnd else ({}, k)
        self.cell, k = self.block(L, k, nc) if ncd else ({}, k)

    @staticmethod
    def block(L, k, n):
        """one set of attributes; line k holds their number and sizes"""
        na = int(L[k].split()[0])
        names = [l.split(",")[0].strip() for l in L[k + 1:k + 1 + na]]
        kinds = [l.split(",")[1].strip() for l in L[k + 1:k + 1 + na]]
        rows = [l.split()[1:] for l in L[k + 1 + na:k + 1 + na + n]]
        out = {}
        for j, (a, t) in enumerate(zip(names, kinds)):
            out[a] = [int(r[j]) if t.startswith("int") else float(r[j].replace("D", "E")) for r in rows]
        return out, k + 1 + na + n


def said(text):
    """LaGriT's output without the lines of the deck's comments"""
    return "\n".join(l for l in text.split("\n") if not l.lstrip().startswith("#"))


# ------------------------------------------------------------ geometry
def sub(a, b):
    return [p - q for p, q in zip(a, b)]


def dot(a, b):
    return sum(p * q for p, q in zip(a, b))


def cross(a, b):
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]


def normal(P):
    """area times unit normal of a polygon, by the right-hand rule"""
    s = [0.0, 0.0, 0.0]
    for i in range(1, len(P) - 1):
        c = cross(sub(P[i], P[0]), sub(P[i + 1], P[0]))
        s = [a + b / 2 for a, b in zip(s, c)]
    return s


def size(a):
    return math.sqrt(dot(a, a))


def plane_area(n, d):
    """area of the plane n.x = d inside the unit cube: a large square in
    the plane is cut at the six sides"""
    m = size(n)
    n, d = [c / m for c in n], d / m
    a = [1, 0, 0] if abs(n[0]) < 0.8 else [0, 1, 0]
    u = cross(n, a)
    u = [c / size(u) for c in u]
    v = cross(n, u)
    P = [[d * n[c] + 9 * (s * u[c] + t * v[c]) for c in range(3)] for s, t in ((-1, -1), (1, -1), (1, 1), (-1, 1))]
    for k in range(3):
        for sign, lim in ((1, 1.0), (-1, 0.0)):
            f = lambda p: sign * (lim - p[k])
            Q = []
            for p, q in zip(P, P[1:] + P[:1]):
                if f(p) >= 0:
                    Q.append(p)
                if f(p) * f(q) < 0:
                    t = f(p) / (f(p) - f(q))
                    Q.append([x + t * (y - x) for x, y in zip(p, q)])
            P = Q
    return size(normal(P)) if len(P) > 2 else 0.0


# ------------------------------------------------------------ judging
class Result:
    def __init__(self):
        self.rows, self.fails, self.pics = [], [], []

    def surface(self, name, M, area=None, tol=1e-9, up=None, on=None, closed=False, one=True, two=True):
        """judge the surface M.
        area     what it must be (None: not checked)
        up       up(center, material): a vector the normal must be along;
                 None: neighbors must be turned the same way
        on       on(vertex number): 0 on the surface
        closed   no open edges, not even on a side of the cube
        one      no two vertices at the same place
        two      no edge of more than two cells"""
        A, turned, use = 0.0, 0, {}
        for (t, ids), mat in zip(M.C, M.mat):
            P = [M.V[i] for i in ids]
            n = normal(P)
            A += size(n)
            if up and dot(n, up([sum(p[c] for p in P) / len(P) for c in range(3)], mat)) <= 0:
                turned += 1
            for i, j in zip(ids, ids[1:] + ids[:1]):
                use.setdefault((min(i, j), max(i, j)), []).append(i < j)
        side = lambda e: any(abs(M.V[e[0]][c] - b) < 1e-9 and abs(M.V[e[1]][c] - b) < 1e-9 for c in range(3) for b in (0, 1))
        holes = sum(1 for e, k in use.items() if len(k) == 1 and (closed or not side(e)))
        crowded = sum(len(k) > 2 for k in use.values()) if two else 0
        if not up:
            turned = sum(1 for k in use.values() if len(k) == 2 and k[0] == k[1])
        off = sum(abs(on(i)) > 1e-9 for i in range(len(M.V))) if on else 0
        double = len(M.V) - len(set(tuple(round(c, 7) + 0.0 for c in p) for p in M.V)) if one else 0
        bad = []
        if not M.C:
            bad.append("empty")
        if area is not None and not abs(A - area) <= tol:
            bad.append("area %.6f, should be %.6f" % (A, area))
        bad += ["%d %s" % (k, w) for k, w in ((holes, "holes"), (crowded, "crowded edges"), (turned, "turned"),
                                              (off, "vertices off"), (double, "double vertices")) if k]
        self.rows.append((name, len(M.V), len(M.C), "%.6f" % A, "-" if area is None else "%.6f" % area,
                          holes, crowded, turned, off, double, not bad))
        if bad:
            self.fails.append("%s: %s" % (name, ", ".join(bad)))

    def test(self, what, ok, note=""):
        """something else that must be true"""
        self.rows.append((what, note, ok))
        if not ok:
            self.fails.append(what + (" (%s)" % note if note else ""))


# ------------------------------------------------------------ pictures
def picture(title, M, w=250, h=250, show=lambda p: True):
    """the surface seen from the right, the front and above; cells whose
    front (the side the normal points to) is seen are blue, from the back
    orange; the cube is gray"""
    a, b = math.radians(60), math.radians(25)
    look = [math.sin(a) * math.cos(b), -math.cos(a) * math.cos(b), math.sin(b)]
    s = 0.56 * w
    X = lambda p: w / 2 + s * ((p[0] - 0.5) * math.cos(a) + (p[1] - 0.5) * math.sin(a))
    Y = lambda p: h / 2 + 8 - s * ((p[2] - 0.5) * math.cos(b) + (-(p[0] - 0.5) * math.sin(a) + (p[1] - 0.5) * math.cos(a)) * math.sin(b))
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%" height="100%" fill="#fff"/>', '<text x="8" y="14" font-weight="bold">%s</text>' % E(title)]
    K = [(x, y, z) for x in (0, 1) for y in (0, 1) for z in (0, 1)]
    o += ['<path d="M%.1f %.1f L%.1f %.1f" stroke="#c0c6cc"/>' % (X(p), Y(p), X(q), Y(q))
          for p in K for q in K if p < q and sum(abs(c - d) for c, d in zip(p, q)) == 1]
    R = []
    for t, ids in M.C:
        P = [M.V[i] for i in ids]
        c = [sum(p[k] for p in P) / len(P) for k in range(3)]
        if show(c):
            R.append((dot(c, look), P))
    for _, P in sorted(R, key=lambda r: r[0]):
        n = normal(P)
        k = dot(n, look) / (size(n) or 1.0)
        base = (84, 160, 235) if k > 0 else (240, 150, 60)
        rgb = tuple(int(v * (0.55 + 0.45 * abs(k))) for v in base)
        o.append('<polygon points="%s" fill="rgb(%d,%d,%d)" stroke="#24292f" stroke-width=".35"/>'
                 % ((" ".join("%.1f,%.1f" % (X(p), Y(p)) for p in P),) + rgb))
    return "".join(o) + "</svg>"


# ------------------------------------------------------------ the decks
def ex01(r, get, text):
    n, d = [1.0, 1.0, 1.0], 1.37
    A = plane_area(n, d)
    for f, w, s in (("a", "threepts", 1), ("b", "ptnorm", 1), ("c", "axes", 1), ("d", "abcd", 1), ("e", "ptnorm, turned", -1)):
        M = get("ex01_" + f)
        r.surface(w, M, A, up=lambda c, m: [s * v for v in n], on=lambda i: dot(M.V[i], n) - d)
        if f in "ae":
            r.pics.append(picture(w, M))
    r.test("a plane that misses the mesh: a message", said(text).count("Nothing found for new mesh object") == 1)
    r.test("a plane that misses the mesh: an empty mesh object",
           re.search(r"mo_n[^#]*?number of nodes = +0 +number of elements = +0", said(text)) is not None)


PLANES = (("a", "z = 0.3", (0, 0, 1), 0.3), ("b", "z = 0.5", (0, 0, 1), 0.5), ("c", "x + y + z = 1.5", (1, 1, 1), 1.5),
          ("d", "x - 2 y + z / 2 = 0.1", (1, -2, 0.5), 0.1), ("e", "x = 0", (1, 0, 0), 0.0),
          ("f", "straight mesh, z = 0.5", (0, 0, 1), 0.5))


def planes(k):
    def f(r, get, text):
        for a, w, n, d in PLANES:
            M = get("ex%02d_%s" % (k, a))
            r.surface(w, M, plane_area(n, d), up=lambda c, m: n, on=lambda i: dot(M.V[i], n) - d)
            if a in "bcd":
                r.pics.append(picture(w, M))
    return f


def ex07(r, get, text):
    ball = 4 * math.pi * 0.33 ** 2
    out = lambda s: lambda c, m: [s * (v - 0.5) for v in c]
    for t in TYPES:
        M = get("ex07_s_" + t)
        r.surface("rad = 0.33, " + t, M, ball, tol=0.06 * ball, up=out(1), on=lambda i: M.node["rad"][i] - 0.33, closed=True)
        r.pics.append(picture("rad = 0.33, " + t, M))
        M = get("ex07_i_" + t)
        r.surface("near = 1/2, " + t, M, up=out(-1), closed=True)
    r.pics.append(picture("near = 1/2, mix", M))


def ex08(r, get, text):
    for t in TYPES:
        M = get("ex08_n_" + t)
        r.surface("noise = 0, " + t, M, on=lambda i: M.node["noise"][i])
        r.pics.append(picture("noise = 0, " + t, M))


def out_of(c, m):
    """out of the half of the cube with material m"""
    return [2 * (c[0] - 0.5), 2 * (c[1] - 0.5), 4 * (c[2] - (0.25 if m == 1 else 0.75))]


def outward(c, m):
    """the side of the box of material m that c is on, as a vector"""
    v = out_of(c, m)
    k = max(range(3), key=lambda i: abs(v[i]))
    return [v[i] if i == k else 0.0 for i in range(3)]


FORMS = (("a", "intrface 1", 4.0, True, True), ("b", "intrface 2", 4.0, True, True), ("c", "intrfac2 1 2", 1.0, False, True),
         ("d", "intrfac2 2 1", 1.0, False, True), ("e", "intrface -all-", 8.0, True, False), ("f", "intrfac2 -all- -all-", 2.0, False, False))


def ex09(r, get, text):
    for t in TYPES:
        for a, w, A, closed, one in FORMS:
            M = get("ex09_%s_%s" % (a, t))
            r.surface("%s, %s" % (w, t), M, A, up=outward, closed=closed, one=one)
            mats = {"a": {1}, "b": {2}, "c": {1}, "d": {2}}.get(a, {1, 2})
            r.test("%s, %s: the cells have the color of" % (w, t), set(M.mat) == mats, "material " + " and ".join(map(str, sorted(mats))))
            if a == "a":
                r.pics.append(picture("%s, %s" % (w, t), M))
    r.pics.append(picture("intrfac2 1 2, mix", get("ex09_c_mix")))


def ex10(r, get, text):
    for t in TYPES:
        M, src = get("ex10_n_" + t), get("s_" + t)
        r.surface("network, " + t, M, 1.0, up=lambda c, m: [0, 0, 1], on=lambda i: M.V[i][2] - HALF)
        r.test("map: the vertex of the mesh at the same place, " + t,
               all(size(sub(src.V[int(k) - 1], p)) < 1e-12 for k, p in zip(M.node["map"], M.V)))
        r.pics.append(picture("network, " + t, M))


def ex11(r, get, text):
    t = said(text)
    for m, n in (("ERROR extract/isosurf: vec must have one number at each vertex", 1),
                 ("ERROR extract/isosurf: itetclr must have one number at each vertex", 1),
                 ("ERROR extract/isosurf: no attribute nothere", 1),
                 ("ERROR extract: the output mesh object must have another name than the input", 1),
                 ("ERROR extract: the input must be a 3D mesh", 1)):
        r.test(m, t.count(m) == n, "%d times" % t.count(m))
    M = get("ex11_v")
    r.surface("vmag = 2.5", M, 1.0, up=lambda c, m: [1, 0, 0])


def ex12(r, get, text):
    M = get("ex12_a")
    n = (0, 0, 1)
    r.surface("z = 0.47", M, 1.0, up=lambda c, m: n, on=lambda i: M.V[i][2] - 0.47)
    r.test("vertices and cells", (len(M.V), len(M.C)) == (160801, 160000), "%d, %d" % (len(M.V), len(M.C)))
    s = int(open(os.path.join(get.work, "ex12_large.seconds")).read())
    r.test("time at most 20 s", s <= 20, "%d s" % s)


def ex13(r, get, text):
    for t in ("quad", "tri"):
        for a, w, nv, nl in (("a", "intrface 1", 12, 12), ("c", "intrfac2 1 2", 5, 4), ("n", "network", 5, 4)):
            M = get("ex13_%s_%s" % (a, t))
            L = sum(size(sub(M.V[i], M.V[j])) for _, (i, j) in M.C)
            r.test("%s, %s: %d vertices, %d lines, length %g" % (w, t, nv, nl, nl / 4.0),
                   (len(M.V), len(M.C)) == (nv, nl) and abs(L - nl / 4.0) < 1e-9, "%d, %d, %.6f" % (len(M.V), len(M.C), L))


CHECK = {"ex01": ex01, "ex07": ex07, "ex08": ex08, "ex09": ex09, "ex10": ex10, "ex11": ex11, "ex12": ex12, "ex13": ex13}
CHECK.update(("ex%02d" % k, planes(k)) for k in range(2, 7))


def doc(deck):
    """the comment at the top of a deck"""
    out = []
    for l in open(deck):
        if not l.startswith("#"):
            break
        l = l[1:].strip()
        if l and not l.startswith("#") and not l.endswith(".lgi"):
            out.append(l)
    return " ".join(out)


class Get:
    """reads WORK/<name>.inp"""
    def __init__(self, work):
        self.work = work

    def __call__(self, name):
        return Mesh(os.path.join(self.work, name + ".inp"))


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"ex\d\d_.*\.lgi$", f)):
        name = fn[:-4]
        r = Result()
        text = open(os.path.join(work, name + ".out"), errors="replace").read()
        if "LaGriT successfully completed" not in text:
            r.fails.append("LaGriT did not finish")
        if "MMVERIFY" in text:
            r.fails.append("MMVERIFY: memory was overwritten")
        try:
            CHECK[name[:4]](r, Get(work), text)
        except (OSError, KeyError, ValueError, IndexError, TypeError) as e:
            r.fails.append("cannot judge: %s %s" % (type(e).__name__, e))
        r.name, r.doc, r.result = name, doc(os.path.join(work, fn)), "FAIL" if r.fails else "PASS"
        res.append(r)
        print("  %-4s  %s%s" % (r.result, name, ("  " + "; ".join(r.fails[:3])) if r.fails else ""))
        with open(os.path.join(logdir, name + ".check"), "w") as f:
            f.write("result %s\n" % r.result)
            f.writelines("%s\n" % " | ".join(map(str, x)) for x in r.rows)
            f.writelines("fail %s\n" % x for x in r.fails)
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (r.name, r.result) for r in res)
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_extract</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_extract</h1>
<p><b>What it does:</b> takes surfaces out of a unit cube with every form of <code>extract</code>: planes, isosurfaces, and
the interface between two materials, from hexes, tets, prisms, pyramids and a mix of them. Python checks the area, looks
for holes, and checks which way the normals point. In the pictures a cell is <b style="color:#2b78c5">blue</b> when its
front, the side its normal points to, is seen, and <b style="color:#c96f14">orange</b> from the back. The cube is gray.
Where surfaces have white gaps inside, they have holes.</p><table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
    for r in res:
        o.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%d</td><td>%s</td></tr>'
                 % (r.name, r.name, r.result, r.result, len(r.rows), E("; ".join(r.fails[:3])) or "-"))
    o.append("</table>")
    for r in res:
        o.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p><div class="row">%s</div>'
                 % (r.name, r.name, r.result, r.result, E(r.doc), "".join(r.pics)))
        S = [x for x in r.rows if len(x) > 3]
        if S:
            o.append("<table><tr><th>surface</th><th>vertices</th><th>cells</th><th>area</th><th>must be</th><th>holes</th>"
                     "<th>crowded</th><th>turned</th><th>off</th><th>double</th></tr>")
            o += ['<tr>%s</tr>' % "".join('<td%s>%s</td>' % ("" if x[-1] or k else ' class="FAIL"', E(str(v))) for k, v in enumerate(x[:-1])) for x in S]
            o.append("</table>")
        T = [x for x in r.rows if len(x) == 3]
        if T:
            o.append("<table><tr><th>must be true</th><th></th><th>result</th></tr>")
            o += ['<tr><td>%s</td><td>%s</td><td class="%s">%s</td></tr>' % (E(a), E(b), "PASS" if k else "FAIL", "yes" if k else "no") for a, b, k in T]
            o.append("</table>")
    npass = sum(r.result == "PASS" for r in res)
    with open(os.path.join(logdir, "summary.html"), "w") as f:
        f.write("\n".join(o) + "</body></html>\n")
    print("\npassed %d   failed %d" % (npass, len(res) - npass))
    return 0 if npass == len(res) and res else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1], sys.argv[2]))
