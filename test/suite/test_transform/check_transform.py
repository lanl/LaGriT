#!/usr/bin/env python3
"""check_transform.py WORKDIR LOGDIR

Judges test_transform (Python 3, standard library only). The decks write
the mesh before (trNN_0) and after every step (trNN_a, ...) with dump /
avs. For every step the place of each vertex after the command is worked
out here from its place before, and compared: the largest distance must
be at most 1e-9. Checked too: which vertices moved, that rotations keep
all distances, the vertices rm marks, and the messages.

Writes LOGDIR/<deck>.check, LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import math
import os
import re
import sys

E = html.escape
TOL = 1e-9


# ------------------------------------------------------------ reading
def read(fn):
    """coordinates and itp1 of the vertices of an AVS file"""
    L = open(fn).read().split("\n")
    n, nc = [int(v) for v in L[0].split()[:2]]
    V = [tuple(float(x) for x in l.split()[1:4]) for l in L[1:n + 1]]
    k = n + nc + 1
    na = int(L[k].split()[0])
    names = [l.split(",")[0].strip() for l in L[k + 1:k + 1 + na]]
    j = 1 + names.index("itp1")
    return V, [int(float(l.split()[j])) for l in L[k + 1 + na:k + 1 + na + n]]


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


def said(text):
    """what LaGriT printed, without the comments of the deck it repeats"""
    return "\n".join(l for l in text.split("\n") if not l.startswith("#"))


# ------------------------------------------------------------ the maps
rad = math.radians


def rotpt(th, ph, c):
    """theta about y (+z toward +x), then phi about z (+x toward +y)"""
    t, f = rad(th), rad(ph)

    def g(p):
        x, y, z = [a - b for a, b in zip(p, c)]
        x, z = x * math.cos(t) + z * math.sin(t), z * math.cos(t) - x * math.sin(t)
        x, y = x * math.cos(f) - y * math.sin(f), x * math.sin(f) + y * math.cos(f)
        return x + c[0], y + c[1], z + c[2]
    return g


def rotln(a, b, th, c=(0, 0, 0)):
    """about the line a b, moved by c; the formula of Rodrigues"""
    a, b = [[u + v for u, v in zip(p, c)] for p in (a, b)]
    k = [v - u for u, v in zip(a, b)]
    m = math.sqrt(sum(v * v for v in k))
    k = [v / m for v in k]
    co, si = math.cos(rad(th)), math.sin(rad(th))

    def g(p):
        v = [x - y for x, y in zip(p, a)]
        d = sum(x * y for x, y in zip(k, v))
        w = (k[1] * v[2] - k[2] * v[1], k[2] * v[0] - k[0] * v[2], k[0] * v[1] - k[1] * v[0])
        return tuple(a[i] + v[i] * co + w[i] * si + k[i] * d * (1 - co) for i in range(3))
    return g


def move(d):
    return lambda p: tuple(a + b for a, b in zip(p, d))


same = move((0, 0, 0))


def mul(s, c=(0, 0, 0)):
    return lambda p: tuple(m + f * (x - m) for x, f, m in zip(p, s, c))


def rtz(f, c):
    """f: (r, theta, z) to the new ones, about the line x, y = c"""
    def g(p):
        x, y = p[0] - c[0], p[1] - c[1]
        r, t, z = f(math.hypot(x, y), math.atan2(y, x), p[2])
        return c[0] + r * math.cos(t), c[1] + r * math.sin(t), z
    return g


def rtp(f, c):
    """f: (r, theta from +z, phi) to the new ones, about c"""
    def g(p):
        x, y, z = [a - b for a, b in zip(p, c)]
        r = math.sqrt(x * x + y * y + z * z)
        r, t, h = f(r, math.acos(z / r), math.atan2(y, x))
        return c[0] + r * math.sin(t) * math.cos(h), c[1] + r * math.sin(t) * math.sin(h), c[2] + r * math.cos(t)
    return g


def local(q):
    """the system of tr07 and tr08: origin (1, 2, 3), x along +y, y along
    +z, z along +x"""
    return 1 + q[2], 2 + q[0], 3 + q[1]


# ------------------------------------------------------------ judging
class Result:
    def __init__(self, work, deck):
        self.rows, self.fails, self.pics, self.work, self.id = [], [], [], work, deck

    def get(self, step):
        return read(os.path.join(self.work, "%s_%s.inp" % (self.id, step)))

    def test(self, what, ok, note=""):
        self.rows.append((what, note, ok))
        if not ok:
            self.fails.append("%s (%s)" % (what, note) if note else what)

    def places(self, step, what, old, new, f, rigid=False):
        """new[i] must be f(old[i]); rigid: distances stay the same"""
        if len(old) != len(new):
            return self.test("%s: %s" % (step, what), False, "%d vertices, should be %d" % (len(new), len(old)))
        D = [math.dist(f(p), q) for p, q in zip(old, new)]
        self.test("%s: %s" % (step, what), all(d <= TOL for d in D),
                  "%d vertices, %d wrong, largest error %.1e" % (len(new), sum(not d <= TOL for d in D), max(D)))
        if rigid:
            e = max(abs(math.dist(old[i], old[j]) - math.dist(new[i], new[j])) for i in range(0, len(old), 7) for j in range(len(old)))
            self.test("%s: distances between vertices stay the same" % step, e <= TOL, "largest change %.1e" % e)

    def steps(self, L, rigid=False):
        """L: (step, what, map) from the mesh before"""
        old = self.get("0")[0]
        for a, w, f in L:
            self.places(a, w, old, self.get(a)[0], f, rigid)
        return old


# ------------------------------------------------------------ pictures
def sides(P):
    """the outside of a grid of 5 x 5 x 5 vertices: (4 corners, side)"""
    at = lambda *q: P[q[0] + 5 * (q[1] + 5 * q[2])]
    F = []
    for k in range(3):
        for e, c in enumerate((0, 4)):
            for u in range(4):
                for v in range(4):
                    Q = []
                    for du, dv in ((0, 0), (1, 0), (1, 1), (0, 1)):
                        q = [u + du, v + dv]
                        q.insert(k, c)
                        Q.append(at(*q))
                    F.append((Q, 2 * k + e))
    return F


#        -x         +x         -y         +y         -z         +z
FILL = ("#9ec5e8", "#6fa8dc", "#b6d3ee", "#9ec5e8", "#c9daf0", "#f6b26b")


def picture(title, old, new, mark=(), w=230, h=230):
    """seen from the right, the front and above. A block of 5 x 5 x 5
    vertices: before, dashed; after, solid, its first top orange. Other
    meshes: vertices before gray, after blue; mark: numbers of vertices
    to draw orange."""
    a, b = rad(60), rad(22)
    X = lambda p: p[0] * math.cos(a) + p[1] * math.sin(a)
    Y = lambda p: p[2] * math.cos(b) + (p[1] * math.cos(a) - p[0] * math.sin(a)) * math.sin(b)
    Z = lambda p: p[2] * math.sin(b) + (p[0] * math.sin(a) - p[1] * math.cos(a)) * math.cos(b)
    P = [q for q in old + new if q == q]
    xs, ys = [X(p) for p in P], [Y(p) for p in P]
    s = min((w - 30) / (max(xs) - min(xs) + 1e-9), (h - 46) / (max(ys) - min(ys) + 1e-9))
    x0, y0 = (max(xs) + min(xs)) / 2, (max(ys) + min(ys)) / 2
    at = lambda p: (w / 2 + s * (X(p) - x0), h / 2 + 8 - s * (Y(p) - y0))
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%%" height="100%%" fill="#fff"/><text x="8" y="14" font-weight="bold">%s</text>' % E(title)]
    if len(old) == 125 and not mark:
        N = [p for p in range(125) if all(c in (0, 4) for c in (p % 5, p // 5 % 5, p // 25))]
        for i in N:
            for d in (4, 20, 100):
                if i + d in N and i // (5 * d // 4) == (i + d) // (5 * d // 4):
                    o.append('<path d="M%.1f %.1f L%.1f %.1f" stroke="#8c959f" stroke-dasharray="4 3"/>' % (at(old[i]) + at(old[i + d])))
        F = sorted(sides(new[-125:]), key=lambda f: sum(Z(p) for p in f[0]))
        o += ['<polygon points="%s" fill="%s" stroke="#0b5394" stroke-width=".7" stroke-linejoin="round"/>'
              % (" ".join("%.1f,%.1f" % at(p) for p in Q), FILL[k]) for Q, k in F]
        return "".join(o) + "</svg>"
    o += ['<circle cx="%.1f" cy="%.1f" r="2" fill="#c3c9d0"/>' % at(p) for p in old]
    o += ['<circle cx="%.1f" cy="%.1f" r="%s" fill="%s"/>' % (at(p) + (("3.2", "#d9730d") if i in mark else ("2.2", "#2b78c5")))
          for i, p in enumerate(new)]
    return "".join(o) + "</svg>"


# ------------------------------------------------------------ the decks
def tr01(r, text):
    old = r.steps((("a", "phi 40", rotpt(0, 40, (0, 0, 0))), ("b", "theta 30", rotpt(30, 0, (0, 0, 0))),
                   ("c", "theta 60, phi 40, center in the middle", rotpt(60, 40, (.5, .5, .5))),
                   ("d", "theta -200, phi 300, center outside", rotpt(-200, 300, (-1, 0, 4))), ("e", "there and back", same)), rigid=True)
    g = rotpt(30, 10, (0, 0, 0))
    r.places("f", "the vertices with z > 0.6 turned, the others not", old, r.get("f")[0], lambda p: g(p) if p[2] > .6 else p)
    new = r.get("g")[0]
    r.places("g", "copy: the first half as before", old, new[:len(old)], same)
    r.places("g", "copy: the second half turned", old, new[len(old):], g)
    for a, t in (("a", "phi 40"), ("b", "theta 30"), ("c", "theta 60, phi 40"), ("d", "theta -200, phi 300"), ("f", "a pset"), ("g", "copy")):
        r.pics.append(picture("%s: %s" % (a, t), old, r.get(a)[0]))


def tr02(r, text):
    z, d = (0, 0, 0), (.5, .5, .5)
    old = r.steps((("a", "line longer than the mesh", rotln((0, 0, -9), (0, 0, 9), 30)), ("b", "line as long as the mesh", rotln(z, (0, 0, 1), 30)),
                   ("c", "line ends in the mesh", rotln(z, (0, 0, .5), 30)), ("d", "line outside", rotln((3, 0, 5), (3, 0, 6), -75)),
                   ("e", "diagonal", rotln(z, d, 120)), ("f", "line moved to xcen", rotln(z, (0, 1, 0), 50, (.5, 0, .5))),
                   ("g", "xcen left out", rotln(z, (1, 0, 0), 90)), ("i", "a line of length 0: nothing changes", same)), rigid=True)
    new = r.get("h")[0]
    r.places("h", "copy: the first half as before", old, new[:len(old)], same)
    r.places("h", "copy: the second half turned", old, new[len(old):], rotln(z, (0, 0, 1), 30))
    r.test("i: one ERROR", said(text).count("ERROR rotateln: the two points of the line are the same") == 1)
    for a, t in (("b", "as long as the mesh"), ("c", "ends in the mesh"), ("d", "outside"), ("f", "moved to xcen"), ("h", "copy")):
        r.pics.append(picture("%s: %s" % (a, t), old, r.get(a)[0]))


def tr03(r, text):
    old = r.steps((("a", "by (1, 2, 3)", move((1, 2, 3))), ("c", "zero", move((-10, -20, -30))), ("d", "zero, x and z", move((-10, 0, -30))),
                   ("e", "center", move((-11, -21.5, -32))), ("f", "center, x and y", move((-11, -21.5, 0)))))
    low = set(old[:20])
    r.places("b", "the first 20 vertices down by 5", old, r.get("b")[0], lambda p: (p[0], p[1], p[2] - 5) if p in low else p)


def tr04(r, text):
    r.steps((("a", "center", move((-1.5, -1.5, -3))), ("b", "center, x and y", move((-1.5, -1.5, 0))), ("c", "zero", move((-1, -1, -3)))))


def tr05(r, text):
    r.steps((("a", "zero, original", same), ("b", "zero, two moves, original", same), ("c", "center, zero, center, original", same),
             ("d", "a move, zero, a move, original: the first move is kept", move((5, 6, 7))), ("e", "center, 1000 moves, original", same),
             ("f", "original twice", same), ("g", "a move, original without zero or center", move((1, 2, 3))), ("h", "once more after original", same)))
    n = said(text).count("trans/original: no zero or center to undo, nothing done.")
    r.test("f, g: the message that there is nothing to undo", n == 2, "%d times" % n)


def tr06(r, text):
    c, d = (-1, -1, 0), (-1, -1, -1)
    old = r.steps((("a", "relative xyz", mul((2, 3, .5))), ("b", "relative xyz, center (1, 1, 1)", mul((2, 3, .5), (1, 1, 1))), ("c", "absolute xyz", move((1, 2, -3))),
                   ("d", "relative rtz", rtz(lambda a, t, z: (2 * a, t / 2, 3 * z), c)), ("e", "absolute rtz, 30 degrees", rtz(lambda a, t, z: (a + 1, t + rad(30), z + 2), c)),
                   ("f", "radius rtz", rtz(lambda a, t, z: (4, t, z), c)), ("g", "relative rtp, r only", mul((2, 2, 2), (.3, .3, .3))),
                   ("h", "relative rtp", rtp(lambda a, t, f: (2 * a, t / 2, f / 4), d)),
                   ("i", "absolute rtp, 10 and 20 degrees", rtp(lambda a, t, f: (a + 1, t + rad(10), f + rad(20)), d)), ("j", "radius rtp", rtp(lambda a, t, f: (4, t, f), d)),
                   ("k", "unknown option: nothing changes", same), ("l", "unknown geometry: nothing changes", same)))
    for m in ("ERROR scale: unknown option wrong", "ERROR scale: unknown geometry wrong"):
        r.test(m, said(text).count(m) == 1)
    for a, t in (("b", "relative xyz"), ("d", "relative rtz"), ("e", "absolute rtz"), ("f", "radius rtz"), ("i", "absolute rtp"), ("j", "radius rtp")):
        r.pics.append(picture("%s: %s" % (a, t), old, r.get(a)[0]))


# a grid of 3 x 3 x 3 vertices, x first
GRID = [(i / 2, j / 2, k / 2) for k in range(3) for j in range(3) for i in range(3)]


def tr07(r, text):
    for n in ("xyz", "rtz", "rtp", "brick", "random", "quadxy", "quadxyz"):
        a, b = r.get(n + "_n")[0], r.get(n + "_l")[0]
        if n == "random":       # other random numbers: only the box can be checked
            q = [(p[1] - 2, p[2] - 3, p[0] - 1) for p in b]
            r.test("random: all in the box of the local system", len(q) > 50 and all(-TOL <= c <= 1 + TOL for p in q for c in p), "%d vertices" % len(q))
        else:
            r.places(n, "made in the local system", a, b, local)
        r.pics.append(picture(n, a, b))
    P = r.get("old")[0]
    r.places("old", "the vertices that were there stay", GRID, P[:27], same)
    r.places("old", "the new ones are in the local system", GRID, P[27:], local)


def tr08(r, text):
    for a, w, f in (("a", "normal again", same), ("b", "saved, normal, restored", local), ("c", "another system, restored", local),
                    ("d", "after three points on one line", local), ("e", "after an unknown option", local)):
        r.places(a, w, GRID, r.get(a)[0], f)
    for m in ("ERROR coordsys/define: the three points are on one line", "ERROR coordsys: unknown option wrong"):
        r.test(m, said(text).count(m) == 1)


def tr09(r, text):
    e = 1e-6
    old = r.get("0")[0]

    def shell(p):
        a = math.sqrt(sum(c * c for c in p))
        return .5 - e <= a <= 1 + e and math.degrees(math.acos(p[2] / a)) <= 45 + e

    def part(p):
        return math.hypot(p[0], p[1]) <= .5 + e and p[2] >= .25 - e
    low = set(old[:25])
    box = lambda p: all(.25 <= c <= .75 for c in p)
    for a, w, f in (("a", "box, with its faces", box), ("b", "box, limits off by round-off", box), ("c", "a quarter of a cylinder", part),
                    ("d", "a cylinder about x = y = 1/2", lambda p: math.hypot(p[0] - .5, p[1] - .5) <= .25 + e and p[2] <= .5 + e),
                    ("e", "a part of a shell", shell),
                    ("f", "a cylinder along x, with coordsys", lambda p: math.hypot(p[1] - .5, p[2] - .5) <= .25 + e and .25 - e <= p[0] <= .75 + e),
                    ("g", "box, of a pset only", lambda p: p in low and all(c <= .5 for c in p)), ("h", "nothing", lambda p: False)):
        P, itp = r.get(a)
        got, want = {i for i, t in enumerate(itp) if t == 21}, {i for i, p in enumerate(old) if f(p)}
        r.test("%s: %s" % (a, w), got == want, "%d marked, %d expected, %d different" % (len(got), len(want), len(got ^ want)))
        r.places(a, "no vertex moves", old, P, same)
        if a in "abcdef":
            r.pics.append(picture("%s: %d marked" % (a, len(got)), old, P, got))


CHECK = {f.__name__: f for f in (tr01, tr02, tr03, tr04, tr05, tr06, tr07, tr08, tr09)}


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"tr\d\d_.*\.lgi$", f)):
        name = fn[:-4]
        r = Result(work, name[:4])
        text = open(os.path.join(work, name + ".out"), errors="replace").read()
        if "LaGriT successfully completed" not in text:
            r.fails.append("LaGriT did not finish")
        if "MMVERIFY" in text:
            r.fails.append("MMVERIFY: memory was overwritten")
        try:
            CHECK[name[:4]](r, text)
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
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_transform</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_transform</h1>
<p><b>What it does:</b> moves and turns meshes with <code>rotatept</code>, <code>rotateln</code>, <code>trans</code> and
<code>scale</code>, makes vertices in the local system of <code>coordsys</code>, and marks vertices with <code>rm</code>.
Python works out where every vertex must go and compares. In the pictures the vertices are <b style="color:#8c959f">gray</b>
before and <b style="color:#2b78c5">blue</b> after the command; the ones <code>rm</code> marked are <b style="color:#d9730d">orange</b>.
Blocks are dashed before and solid after; the orange side was on top.</p><table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
    for r in res:
        o.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%d</td><td>%s</td></tr>'
                 % (r.name, r.name, r.result, r.result, len(r.rows), E("; ".join(r.fails[:3])) or "-"))
    o.append("</table>")
    for r in res:
        o.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p><div class="row">%s</div>'
                 % (r.name, r.name, r.result, r.result, re.sub(r" (?=[a-l](, [a-l])*: )", "<br>", E(r.doc)), "".join(r.pics)))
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
