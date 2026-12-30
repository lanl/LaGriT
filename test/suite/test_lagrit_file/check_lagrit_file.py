#!/usr/bin/env python3
"""check_lagrit_file.py WORKDIR LOGDIR     judges test_lagrit_file
check_lagrit_file.py --damage WORKDIR   makes the damaged files dam01.lg ...

The files of dump / lagrit are read by lagrit_file.py and compared: every
number must be the same, to the last bit. The deck of the first run has
the name lfNN_..._0, those of the restarts _1 (from ascii) and _2 (from
binary). Python 3, standard library only.
"""
import html
import os
import re
import struct
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lagrit_file import LagritFile  # noqa: E402

E = html.escape


# ------------------------------------------------------------ comparing
def same(a, b, eps=0):
    """the same numbers and words (-0. is 0.); eps for files with 13 digits"""
    if a is None or b is None or len(a) != len(b):
        return a is b
    return all(x == y or (eps and isinstance(x, float) and abs(x - y) <= eps * abs(x)) for x, y in zip(a, b))


def compare(A, B, eps=0, only=None, extra=None):
    """what is different in B; only: these mesh objects of B are looked at.
    ipointi, ipointj: read sets them to all vertices of the current mesh"""
    o = []
    if not all(same([x], [B.glob.get(k)], eps) for k, x in A.glob.items()):
        o.append("global values")
    if A.head[0] != B.head[0] and not only:
        o.append("number of mesh objects")
    if A.names != [m for m in B.names if not only or m in A.names]:
        o.append("names of the mesh objects %s" % B.names)
    if list(A.geom) != list(B.geom):
        o.append("names of the geometries %s" % list(B.geom))
    for g, x in A.geom.items():
        y = B.geom.get(g, [[]] * 4)
        o += ["geometry %s: %s" % (g, w) for w, p, q in zip(("counts", "surfaces", "regions", "mregions"), x, y) if not same(p, q, eps)]
    for m in A.names:
        x, y = A.mo[m], B.mo.get(m, {})
        for k, (head, val, info) in x.items():
            if k not in y:
                o.append("%s: no %s" % (m, k))
            elif k not in ("ipointi", "ipointj"):
                o += ["%s %s: %s" % (m, k, w) for w, p, q in (("head", head, y[k][0]), ("values", val, y[k][1]), ("value", info[:3], y[k][2][:3])) if not same(p, q, eps)]
        # attributes that every mesh object gets when it is made
        o += ["%s: new %s is not 0" % (m, k) for k in y if k not in x and any(y[k][1] or [])]
    return o


def size(F):
    n = sum(len(v[1] or [0]) for m in F.mo.values() for v in m.values()) + len(F.glob) + sum(len(p) for g in F.geom.values() for p in g)
    return "%d mesh objects, %d geometries, %d values" % (len(F.names), len(F.geom), n)


# ------------------------------------------------------------ pictures
COL = ["#9dc3e6", "#f4b06a", "#b5d8a5", "#d9a6d2", "#f1e08a", "#cccccc"]


def svg(title, body, w=260, h=250):
    return ('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" font-family="Helvetica,Arial,sans-serif" font-size="12">'
            '<text x="8" y="15">%s</text>%s</svg>' % (w, h, w, E(title), body))


def tets(F, m, title):
    """the outside of a tet mesh, seen from the front, by itetclr"""
    a = F.mo[m]
    x, y, z = [a[k][1] for k in ("xic", "yic", "zic")]
    it, c = a["itet"][1], a["itetclr"][1]
    n = {}
    for i in range(a["nelements"][2][0]):
        v = [k - 1 for k in it[4 * i:4 * i + 4]]
        for j in range(4):
            f = v[:j] + v[j + 1:]
            n.setdefault(tuple(sorted(f)), []).append(i)
    T = [(sum(y[k] for k in f) / 3, f, c[t[0]]) for f, t in n.items() if len(t) == 1]
    p = [(20 + 200 * a_ + 25 * b, 235 - 180 * c_ - 25 * b) for a_, b, c_ in zip(x, y, z)]
    return svg(title, "".join('<path d="M%sZ" fill="%s" stroke="#333" stroke-width=".6"/>'
                              % ("L".join("%.1f %.1f" % p[k] for k in f), COL[(k_ - 1) % 6]) for _, f, k_ in sorted(T, reverse=True)))


def points(F, m, title):
    """the vertices of the middle plane y = 0, by the last pset n1 to n4 they are in"""
    a = F.mo[m]
    x, y, z = [a[k][1] for k in ("xic", "yic", "zic")]
    w, names = a["isetwd"][1], [s for s in a["psetnames"][1]]
    o = ""
    for i in range(len(x)):
        if abs(y[i]) < 1e-9:
            s = [k for k in range(4) if w[i] >> names.index("n%d" % (k + 1)) & 1]
            o += '<circle cx="%.1f" cy="%.1f" r="8" fill="%s" stroke="#333" stroke-width=".6"/>' % (130 + 105 * x[i], 135 - 100 * z[i], COL[s[-1]] if s else "#fff")
    return svg(title, o)


# ------------------------------------------------------------ the decks
class Result:
    def __init__(self, work, name, text):
        self.work, self.name, self.text = work, name, text
        self.rows, self.fails, self.pics = [], [], []

    def file(self, f):
        return LagritFile(os.path.join(self.work, f))

    def test(self, what, ok, note=""):
        self.rows.append((what, note, ok))
        if not ok:
            self.fails.append("%s: %s" % (what, note))

    def equal(self, a, b, eps=0, **k):
        A, B = self.file(a), self.file(b)
        d = compare(A, B, eps, **k)
        self.test("%s = %s%s" % (b, a, " to 13 digits" if eps else ""), not d, "; ".join(d[:4]) or size(A))

    def said(self, w, n=1):
        k = self.text.count(w)
        self.test("message: " + w, k == n, "%d times" % k)


def scene(r):
    """first run _0, restarts _1 and _2"""
    k, q = r.name[:4], r.name[-1]
    if q == "0":
        r.equal(k + "_0b.lg", k + "_0a.lg")
    else:
        for x in "ab":
            r.equal("%s_0%s.lg" % (k, x), "%s_%s%s.lg" % (k, q, x))
        r.said("ERROR: read", 0)
        if os.path.exists(os.path.join(r.work, k + "_0m.lg")):
            r.equal(k + "_0m.lg", "%s_%sm.lg" % (k, q))
    t = ("first run", "restart from ascii", "restart from binary")[int(q)]
    if k == "lf01":
        r.pics += [tets(r.file("lf01_%s%s.lg" % (q, x)), "a", s) for x, s in (("a", t), ("m", t + ", later"))]
    if k == "lf06":
        r.pics.append(points(r.file("lf06_%sm.lg" % q), "a", t + ": r1 to r4"))
    if r.name == "lf02_attributes_0":
        a = r.file("lf02_0a.lg").mo["a"]
        # LaGriT reads 1.e-300 from a deck with an error in the last digits
        for n, i, v in (("vd", 1, -1.2345678901234567e300), ("vd", 0, 1e-300), ("vd", 4, .1), ("vd", 5, 123456789.12345678),
                        ("w1", 0, 4 * 10**18), ("w2", 0, -8 * 10**18), ("vi", 0, -2147483647), ("ch", 0, "abc")):
            if a[n][1]:
                r.test("%s(%d) is the number of the deck" % (n, i + 1), a[n][1][i] == v or n == "vd" and i < 2 and abs(a[n][1][i] / v - 1) < 1e-13, repr(a[n][1][i]))
        g = r.file("lf02_0a.lg").glob
        r.test("time is the number of the deck", g["time"] == 1500000000000.25, repr(g["time"]))


def used(r):
    for k, x in ((7, "b"), (6, "a"), (4, "b"), (3, "a"), (8, "b"), (1, "a"), (9, "b"), (2, "a")):
        r.equal("lf%02d_0%s.lg" % (k, x), "lf10_%02d.lg" % k, only=True)
    r.said("ERROR", 0)


def v340(r):
    r.equal("v340_ascii.lg", "lf12_1.lg")
    r.equal("v340_binary.lg", "lf12_2.lg")
    r.said("WARNING: read / lagrit: the time in the file is not readable, 0 is used")
    r.said("ERROR", 0)
    r.test("the mesh of v340_time.lg is there", len(r.file("lf12_3.lg").mo["a"]["xic"][1]) == 8)


def damaged(r):
    r.said("ERROR: read / lagrit: ", len(DAMAGE))
    F = r.file("lf13.lg")
    r.test("LaGriT works on: a box and a mesh of 27 vertices", F.geom.get("-defaultgeom-", [[0]])[0][0] == 1 and len(F.mo["q"]["xic"][1]) == 27)
    r.test("no part of a mesh object is left", F.names == ["q"], str(F.names))


def cut(n):
    return lambda b: b[:n(b)]


def put(old, new):
    return lambda b: b.replace(old, new, 1)


# file, what is done to it
DAMAGE = [("lf01_0a.lg", cut(lambda b: 5)), ("lf01_0a.lg", cut(lambda b: 700)), ("lf06_0a.lg", cut(lambda b: 3000)),
          ("lf01_0a.lg", cut(lambda b: len(b) // 2)), ("lf01_0b.lg", cut(lambda b: 5)), ("lf01_0b.lg", cut(lambda b: 700)),
          ("lf06_0b.lg", cut(lambda b: 3000)), ("lf01_0b.lg", cut(lambda b: len(b) // 2)),
          ("lf04_0a.lg", put(b"\n         3", b"\n        -3")),
          ("lf06_0a.lg", put(b"\n         1         7", b"\n         1     70000")),
          ("lf01_0a.lg", put(b"E+000", b"x+000")),
          ("lf04_0b.lg", put(struct.pack("<qq", 3, 1), struct.pack("<qq", 10**12, 1)))]


def damage(work):
    for i, (f, how) in enumerate(DAMAGE, 1):
        b = open(os.path.join(work, f), "rb").read()
        c = how(b)
        if c == b:
            print("dam%02d.lg: not damaged" % i)
        with open(os.path.join(work, "dam%02d.lg" % i), "wb") as g:
            g.write(c)


CHECK = {"lf10": used, "lf11": lambda r: (r.equal("lf11_0a.lg", "lf11_1a.lg"), r.said("ERROR", 0)), "lf12": v340, "lf13": damaged}


def doc(deck):
    L = [s.strip("# \n") for s in open(deck) if s.startswith("#")]
    return " ".join(s for s in L[1:] if s and not s.endswith(".lgi"))


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"lf\d\d_.*\.lgi$", f)):
        name = fn[:-4]
        text = open(os.path.join(work, name + ".out"), errors="replace").read()
        r = Result(work, name, text)
        if "LaGriT successfully completed" not in text:
            r.fails.append("LaGriT did not finish")
        if "MMVERIFY" in text:
            r.fails.append("MMVERIFY: memory was overwritten")
        try:
            CHECK.get(name[:4], scene)(r)
        except (OSError, KeyError, ValueError, IndexError, TypeError, struct.error) as e:
            r.fails.append("cannot judge: %s %s" % (type(e).__name__, e))
        r.doc, r.result = doc(os.path.join(work, fn)), "FAIL" if r.fails else "PASS"
        res.append(r)
        print("  %-4s  %s%s" % (r.result, name, ("  " + "; ".join(r.fails[:2]))[:150] if r.fails else ""))
        with open(os.path.join(logdir, name + ".check"), "w") as f:
            f.write("result %s\n" % r.result)
            f.writelines("%s\n" % " | ".join(map(str, x)) for x in r.rows)
            f.writelines("fail %s\n" % x for x in r.fails)
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (r.name, r.result) for r in res)
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_lagrit_file</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_lagrit_file</h1>
<p><b>What it does:</b> writes restart files with <code>dump / lagrit</code>, ascii and binary, and reads them with <code>read / lagrit</code>
in a new run of LaGriT. That run writes both files again, then goes on with more commands, as the first run did. Python reads all files and compares
every number: the restart must change nothing, to the last bit. The pictures are drawn from the files.</p>
<table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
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
    if sys.argv[1] == "--damage":
        damage(sys.argv[2])
    else:
        sys.exit(main(sys.argv[1], sys.argv[2]))
