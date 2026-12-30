#!/usr/bin/env python3
"""check_stack.py WORKDIR LOGDIR

Judges test_stack (Python 3, standard library only). The stack commands
are read from the decks, the surfaces from their files. Every elevation,
layer type, material and cell of the stack is worked out here and
compared with the AVS files that LaGriT wrote, and so are the prisms and
hexes of stack / fill. Mesh objects from lagrit files are compared with
those written before.

Writes LOGDIR/<deck>.check, LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import math
import os
import re
import sys

E = html.escape


# ------------------------------------------------------------ reading
class Mesh:
    """an AVS file: V vertices, C cells (type, vertices from 0), clr the
    itetclr, A and B the attributes of vertices and cells by name"""

    def __init__(self, fn):
        L = open(fn).read().split("\n")
        n, nc = [int(v) for v in L[0].split()[:2]]
        self.V = [tuple(float(x) for x in l.split()[1:4]) for l in L[1:n + 1]]
        c = [l.split() for l in L[n + 1:n + nc + 1]]
        self.C = [(w[2], [int(i) - 1 for i in w[3:]]) for w in c]
        self.clr = [int(w[1]) for w in c]
        self.A, k = self.table(L, n + nc + 1, n)
        self.B, k = self.table(L, k, nc)

    @staticmethod
    def table(L, k, n):
        m = int(L[k].split()[0]) if k < len(L) and L[k].split() else 0
        if not m:
            return {}, k
        names = [l.split(",")[0].strip() for l in L[k + 1:k + 1 + m]]
        rows = [l.split()[1:] for l in L[k + 1 + m:k + 1 + m + n]]
        return {a: [float(r[j]) for r in rows] for j, a in enumerate(names)}, k + 1 + m + n

    @property
    def imt(self):
        return [int(v) for v in self.A["imt1"]]

    def same(self, m):
        return (self.V, self.C, self.clr, self.A, self.B) == (m.V, m.C, m.clr, m.A, m.B)

    def places(self, i):
        """the coordinates of the vertices of cell i"""
        return [self.V[k] for k in self.C[i][1]]


def doc(deck):
    """the comment at the top of a deck"""
    out, n = [], 0
    for l in open(deck):
        n += l.startswith("####")
        if n > 1:
            break
        l = l[1:].strip()
        if l and not l.startswith("#") and not l.endswith(".lgi"):
            out.append(l)
    return " ".join(out)


def said(text):
    """what LaGriT printed, without the comments of the deck it repeats"""
    return "\n".join(l.rstrip() for l in text.split("\n") if not l.startswith("#"))


# ------------------------------------------------------------ geometry
sub = lambda a, b: (a[0] - b[0], a[1] - b[1], a[2] - b[2])
dot = lambda a, b: a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
cross = lambda a, b: (a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0])
mean = lambda P: tuple(sum(p[k] for p in P) / len(P) for k in range(3))
# the faces of the cells; AVS files have the top of a pyramid first
FACES = {"hex": ((0, 1, 2, 3), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)),
         "prism": ((0, 1, 2), (3, 4, 5), (0, 1, 4, 3), (1, 2, 5, 4), (2, 0, 3, 5)),
         "pyr": ((1, 2, 3, 4), (0, 1, 2), (0, 2, 3), (0, 3, 4), (0, 4, 1)),
         "tet": ((0, 1, 2), (0, 1, 3), (1, 2, 3), (2, 0, 3)), "tri": ((0, 1, 2),), "quad": ((0, 1, 2, 3),)}


def volume(P, t):
    """of a 3D cell: from its middle to each triangle of its faces"""
    g, v = mean(P), 0
    for f in FACES[t]:
        Q = [P[i] for i in f]
        q = mean(Q) if len(Q) > 3 else None
        T = [(Q[i], Q[(i + 1) % len(Q)], q) for i in range(len(Q))] if q else [Q]
        v += sum(abs(dot(sub(a, g), cross(sub(b, g), sub(c, g)))) for a, b, c in T) / 6
    return v


# ------------------------------------------------------------ judging
class Result:
    def __init__(self, work, deck, text):
        self.rows, self.fails, self.pics, self.work, self.id = [], [], [], work, deck
        self.text = said(text)

    def path(self, f):
        return os.path.join(self.work, "%s_%s" % (self.id, f))

    def has(self, s):
        return os.path.exists(self.path(s + ".inp"))

    def mesh(self, s):
        return Mesh(self.path(s + ".inp"))

    def test(self, what, ok, note=""):
        self.rows.append((what, note, ok))
        if not ok:
            self.fails.append("%s (%s)" % (what, note) if note else what)

    def said(self, m, n=1):
        k = self.text.count(m)
        self.test("message: " + m, k == n, "%d times" % k)

    def unchanged(self, *pairs):
        for a, b in pairs:
            self.test("%s has not changed" % a, self.mesh(a).same(self.mesh(b)))

    def exists(self, want):
        """the mesh objects at the end of the deck: no internal one left"""
        got = set(re.findall(r"Mesh Object name: *(\S+)", self.text.split("\ncmo/list")[-1])) - {"-default-"}
        self.test("the mesh objects at the end", got == set(want.split()), " ".join(sorted(got)))


# ------------------------------------------------------------ pictures
COLORS = ("#9cc3e6", "#f6b26b", "#b6d7a8", "#d5a6bd", "#ffe599", "#c9c2ec")
TYPE = {-1: "#1f2328", -2: "#1f2328", 0: "#1f2328", 1: "#cf222e", 2: "#0969da"}


def section(title, S, w=250, h=220):
    """the stack S cut at its smallest y: the units in the colors of their
    material; surfaces black, buffers red, refinement layers blue"""
    y = min(p[1] for p in S.V)
    n = S.n
    row = sorted((i for i in range(n) if S.V[i][1] == y), key=lambda i: S.V[i][0])
    x, z = [S.V[i][0] for i in row], [p[2] for p in S.V]
    X = lambda v: 12 + (v - x[0]) * (w - 24) / (x[-1] - x[0])
    Y = lambda v: h - 10 - (v - min(z)) * (h - 40) / (max(z) - min(z))
    line = lambda k: ["%.1f,%.1f" % (X(S.V[i][0]), Y(S.V[k * n + i][2])) for i in row]
    m = len(S.C) // S.layers
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%%" height="100%%" fill="#fff"/><text x="8" y="14" font-weight="bold">%s</text>' % E(title)]
    cs = sorted(set(S.clr))
    for k in range(S.layers - 1):
        o.append('<polygon points="%s" fill="%s"/>' % (" ".join(line(k) + line(k + 1)[::-1]), COLORS[cs.index(S.clr[k * m]) % len(COLORS)]))
    for k in sorted(range(S.layers), key=lambda k: -S.type[k * n]):
        o.append('<polyline points="%s" fill="none" stroke="%s" stroke-width="%s"/>' % (" ".join(line(k)), TYPE[S.type[k * n]], 1 if S.type[k * n] > 0 else 2))
    return "".join(o) + "</svg>"


# ------------------------------------------------------------ the model
class Command:
    """the words of a stack / layers command"""

    def __init__(self, text):
        w = [x for x in re.split(r"[\s/,&]+", text) if x][2:]
        num = lambda s: re.fullmatch(r"[-+.\d]+", s) is not None
        self.type = w.pop(0) if w[0] in ("avs", "gmv") else "avs"
        self.box = [float(w.pop(0)) for _ in range(4)] if num(w[0]) else None
        self.files, self.opt, self.numbers = [], {}, False
        while w and w[0] not in ("trunc", "truncate", "buffer", "buf", "pinch", "dpinch", "dmin", "move", "flip"):
            f, v = w.pop(0), []
            while w and num(w[0]):
                v.append(int(w.pop(0)))
            self.numbers |= bool(v)
            self.files.append([f, v[0] if v else len(self.files) + 1, v[1] if len(v) > 1 else 0])
        while w:
            o = {"truncate": "trunc", "buf": "buffer"}.get(w[0], w[0])
            w.pop(0)
            self.opt[o] = float(w.pop(0)) if w and num(w[0]) else None


def model(c, read):
    """what stack / layers must make: the layers from the bottom, each
    [elevations, type, materials], and the first surface"""
    F = [read(f) for f, _, _ in c.files]
    A = F[0]
    if c.box:
        keep = [i for i, p in enumerate(A.V) if c.box[0] <= p[0] <= c.box[2] and c.box[1] <= p[1] <= c.box[3]]
        new = {k: i for i, k in enumerate(keep)}
        for M in F:
            q = [i for i, (t, v) in enumerate(M.C) if all(k in new for k in v)]
            M.V, M.clr, M.C = [M.V[k] for k in keep], [M.clr[i] for i in q], [(M.C[i][0], [new[k] for k in M.C[i][1]]) for i in q]
    Z = [[p[2] for p in M.V] for M in F]
    nf, pinch, buf = len(F), c.opt.get("pinch") or 0, c.opt.get("buffer")
    if "trunc" in c.opt:
        t = int(c.opt["trunc"] or nf)
        T = Z[t - 1][:]
        for k in range(t):
            Z[k] = [b if b - a < pinch else a for a, b in zip(Z[k], T)]
    clr = lambda k: [c.files[k][1]] * len(F[k].C) if c.numbers or buf else F[k].clr
    L, low = [[Z[0], -1, clr(0)]], Z[0]
    for k in range(1, nf):
        up = Z[k]
        r = c.files[k][2]
        th = [max(0, b - a) for a, b in zip(low, up)]
        N = []
        if buf and k > 1:
            N.append(([a + (buf if t > buf else t / 2) for a, t in zip(low, th)], 1))
        N += [([a + t * i / (r + 1) for a, t in zip(low, th)], 2) for i in range(1, r + 1)]
        if buf and k < nf - 1:
            N.append(([b - buf if t > buf else a + t / 2 for a, b, t in zip(low, up, th)], 1))
        N.append((up, 0))
        for z, ty in N:
            below = L[-1][0]
            z = [a if b - a < pinch else b for a, b in zip(below, z)]
            L.append([z, ty, clr(k if ty == 0 else k - 1)])
        low = L[-1][0]
    L[-1][1] = -2
    return L, A


# ------------------------------------------------------------ the decks
def signed(P):
    """six times the volume of a prism or hex, cut into tets from its first
    vertex; positive when the upper cell is above"""
    n = len(P) // 2
    v = 0
    for k in range(1, n - 1):
        a, b, c, d, e, f = P[0], P[k], P[k + 1], P[n], P[n + k], P[n + k + 1]
        for t in ((a, b, c, d), (b, c, d, e), (c, d, e, f)):
            s = dot(sub(t[1], t[0]), cross(sub(t[2], t[0]), sub(t[3], t[0])))
            v += s
    return v


class Stack:
    """a deck: its stack commands, each with the letter of its dump"""

    def __init__(self, r):
        self.r = r
        fn = [f for f in os.listdir(r.work) if f.startswith(r.id) and f.endswith(".lgi")][0]
        t = re.sub(r"&\s*\n", " ", open(os.path.join(r.work, fn)).read())
        self.cmd = {}
        for c, k in re.findall(r"\n(stack / layers[^\n]*)\n(?:cmo / setatt[^\n]*\n)?dump / avs / \w+_(\w)\.inp", t):
            self.cmd[k] = Command(c)

    def read(self, f):
        f = {"g1.gmv": "s1.inp", "g2.gmv": "s2.inp", "g4.gmv": "s4.inp", "b1.gmv": "s1.inp", "b2.gmv": "s2.inp", "b4.gmv": "s4.inp"}.get(f, f)
        return Mesh(os.path.join(self.r.work, f))

    def get(self, k):
        """the stack k as LaGriT wrote it"""
        S = self.r.mesh(k)
        S.type = [int(v) for v in S.A["layertyp"]]
        return S

    def check(self, k, beads=False, fill=True, down=False, note=""):
        """compare stack k and its prisms or hexes with the model"""
        r, c = self.r, self.cmd[k]
        L, A = model(c, self.read)
        S = self.get(k)
        n, m = len(A.V), len(A.C)
        S.n, S.layers = n, len(L)
        T = lambda s: "%s: %s" % (k, s)
        r.test(T("number of layers"), len(S.V) == n * len(L) and len(S.C) == m * len(L), "%g, must be %d" % (len(S.V) / n, len(L)))
        if len(S.V) != n * len(L):
            return S, L
        r.test(T("x and y of every vertex"), all(math.dist(p[:2], A.V[i % n][:2]) < 2e-6 for i, p in enumerate(S.V)))
        if not beads:
            e = max(abs(p[2] - L[i // n][0][i % n]) for i, p in enumerate(S.V))
            r.test(T("elevation of every vertex"), e < 1e-9, "largest difference %.0e" % e)
        r.test(T("layertyp"), S.type == [l[1] for l in L for _ in range(n)], " ".join(str(l[1]) for l in L))
        r.test(T("itetclr"), S.clr == [v for l in L for v in l[2]], " ".join(str(l[2][0]) for l in L))
        same = all(set(v) == {i + (j // m) * n for i in A.C[j % m][1]} and t == A.C[0][0] for j, (t, v) in enumerate(S.C))
        r.test(T("the cells of each layer are those of the first surface"), same)
        r.pics.append(section("%s: %s" % (k, note), S))
        if fill:
            F = r.mesh(k + "f")
            # AVS files have the upper face first
            h = len(A.C[0][1])
            F.C = [(t, v[h:] + v[:h]) for t, v in F.C]
            r.test(T("fill: vertices"), F.V == S.V)
            r.test(T("fill: each cell joins a cell and the one above"), len(F.C) == m * (len(L) - 1) and all(
                v == S.C[j][1] + S.C[j + m][1] and t == {3: "prism", 4: "hex"}[len(S.C[0][1])] for j, (t, v) in enumerate(F.C)), "%d %s" % (len(F.C), F.C[0][0]))
            r.test(T("fill: itetclr of the surface below"), F.clr == S.clr[:len(F.C)])
            mat = {i: S.clr[j] for j, (_, v) in enumerate(F.C) for i in v}
            r.test(T("fill: imt of the cells above"), F.imt == [mat[i] for i in range(len(F.V))])
            v = [signed(F.places(j)) for j in range(len(F.C))]
            z = [p[2] for p in F.V]
            want = sum(abs(signed([(p[0], p[1], 0) for p in A.places(j)] + [(p[0], p[1], 1) for p in A.places(j)])) / 6 / len(A.C[j][1])
                       * sum(z[(len(L) - 1) * n + i] - z[i] for i in A.C[j][1]) for j in range(m)) if len(A.C[0][1]) == 3 else None
            if want is not None:
                r.test(T("fill: volume between bottom and top"), abs(abs(sum(v)) / 6 - want) < 1e-9 * want, "%.10g" % (abs(sum(v)) / 6))
            r.test(T("fill: no cell is inside out" if not down else "fill: all cells inside out"), max(v) < 1e-9 if down else min(v) > -1e-9)
        return S, L


def plain(*notes):
    def f(r):
        s = Stack(r)
        for k, t in zip("abcdefg", notes):
            s.check(k, note=t)
        r.said("ERROR", 0)
        return s
    return f


sk01 = plain("triangles", "quads", "refined 3, 2", "numbers 4, -, 6 1, -")
sk02 = plain("colors of the files", "numbers", "numbers, buffers", "no numbers, buffers")
sk03 = plain("buffer 1", "buffer 3", "buffer .5, refined", "two surfaces", "buffer 12, refined")
sk04 = plain("trunc", "trunc 3, buffer 1", "trunc 2", "trunc 4, refined", "trunc 4, pinch 5")
sk05 = plain("no pinch", "pinch 3", "pinch 9", "pinch without number", "pinch 1, buffer 1.5")


def sk06(r):
    s = Stack(r)
    for k, t in zip("abcdef", ("default", "move 1", "move 2", "move 3", "dmin only", "with buffers")):
        S, L = s.check(k, beads=True, note=t)
        o = s.cmd[k].opt
        lo, hi, mv = o.get("dpinch") or 0, o["dmin"], int(o.get("move") or 3)
        n, bad, one = S.n, 0, 0
        for i in range(n):
            z, w = [l[0][i] for l in L], [S.V[j * n + i][2] for j in range(len(L))]
            d = [b - a for a, b in zip(w, w[1:])]
            old = [b - a for a, b in zip(z, z[1:])]
            bad += any(1e-9 < abs(v) < hi - 1e-9 or v < -1e-9 for v in d) or w[0] != z[0] or abs(w[-1] - z[-1]) > 1e-9
            B = [j for j, v in enumerate(old) if 0 < v < hi]
            if len(B) == 1 and 0 < B[0] < len(old) - 1 and min(old[B[0] - 1], old[B[0] + 1]) > 2 * hi:
                j = B[0]            # one short interval: every elevation is known
                e = (0 if old[j] <= lo else hi) - old[j]
                x = z[:]
                x[j] -= {1: e / 2, 2: 0, 3: e}[mv]
                x[j + 1] += {1: e / 2, 2: e, 3: 0}[mv]
                one += 1
                bad += max(abs(p - q) for p, q in zip(x, w)) > 1e-9
        r.test("%s: every interval is 0 or at least %g, bottom and top stay" % (k, hi), not bad, "%d columns" % n)
        if k != "f":
            r.test("%s: columns with one short interval, worked out" % k, one > 3, "%d" % one)
    r.said("ERROR", 0)
    r.test("a and d are the same", r.mesh("a").same(r.mesh("d")))


def sk07(r):
    s = plain("down, flip", "quads, flip", "one is down", "mixed")(r)
    s.check("e", down=True, note="all down")
    r.said("WARNING: stack / layers:         32 cells of each surface point down: use flip.")


def sk08(r):
    plain("box 0 0 4 2", "box 1 0 4 3, trunc", "GMV text", "GMV binary")(r)


def sk09(r):
    s = Stack(r)
    s.check("a", note="files named as options")
    S, L = s.check("b", note="made twice")
    r.test("b: my_att is there", S.A.get("my_att") == [4] * len(S.V))
    for m, f in (("def1", "s1"), ("def2", "s2"), ("cmonxt", "s3"), ("cmoprev", "s4")):
        r.test("c: %s is as before" % m, r.mesh(m).V == s.read(f + ".inp").V)
    s.check("d", note="x, y differ by 1e-6")
    s.check("e", note="filled into itself")
    r.said("ERROR", 0)
    r.exists("def1 def2 cmonxt cmoprev st_a f_a two f_b st_d f_d st_e")


def sk10(r):
    r.unchanged(("k1", "k2"))
    why = ("two or more surface files are needed", "no file nofile.inp", "not the same number and type of vertices and cells as the other surfaces:\n  big.inp",
           "not the same number and type of vertices and cells as the other surfaces:\n  q2.inp", "25 vertices have another x, y than below (up to 5.000E-01, vertex 1): off.inp",
           "cell 1 has other vertices than in the first surface: diag.inp", "a surface must have triangles only or quads only: mix.inp", "trunc 7: there are 3 surfaces",
           "negative refinement number: s2.inp", "not an option, and the numbers after a file must be integers: s2.inp", "a number without a file name", "a number is needed after buffer",
           "the distance after buffer must be > 0", "pinch must not be larger than buffer", "dpinch must not be larger than dmin", "dmin is too large: the column of vertex 1 is 3.00000E+01 high",
           "move is 1 (both ways), 2 (above) or 3 (below)", "no option refine", "the option is not available: layerclr", "no file foo", "the box needs 4 numbers",
           "the box is minx, miny, maxx, maxy: min < max", "no cell in the box: s1.inp")
    r.said("ERROR: stack / layers: no stack is made:\n", len(why))
    one = " ".join(r.text.split())          # long reasons go over two lines
    for w in why:
        n = one.count("no stack is made: " + " ".join(w.split()))
        r.test("message: " + " ".join(w.split()), n == 1, "%d times" % n)
    r.said("ERROR: stack / fill: not a stack of layers made by stack / layers: plain")
    r.said("ERROR: stack / fill: no mesh object nothere")
    r.said("ERROR: stack / fill needs two names")
    r.said("ERROR: stack / fill: no words but the two names", 2)
    r.said("ERROR: stack: the options are layers and fill")
    r.said("error in command : ", len(why) + 6)
    r.exists("keep plain")


def near(r, what, a, b, eps):
    """mesh b must be mesh a; reals may differ by the part eps"""
    A, B = r.mesh(a), r.mesh(b)
    if not eps:
        r.test(what, B.same(A), "%d vertices" % len(B.V))
        return
    ok = (A.C, A.clr, sorted(A.A), sorted(A.B)) == (B.C, B.clr, sorted(B.A), sorted(B.B))
    e = max(abs(x - y) / max(1, abs(x)) for p, q in zip([sum(map(list, A.V), [])] + [A.A[k] for k in A.A] + [A.B[k] for k in A.B],
                                                        [sum(map(list, B.V), [])] + [B.A[k] for k in A.A] + [B.B[k] for k in A.B]) for x, y in zip(p, q))
    r.test(what, ok and e < eps, "largest difference %.0e" % e)


def sk11(r):
    for k, m, t in ((1, "ab", "default"), (2, "ab", "binary"), (3, "ab", "ascii"), (4, "a", "one, binary"), (5, "a", "one, ascii")):
        for x in m:
            near(r, "%d (%s): mesh object %s" % (k, t, x), "0" + x, "%d%s" % (k, x), 1e-12 if "ascii" in t else 0)
    for t, w in (("THE PSET  p1  HAS          5 POINTS", "pset p1"), ("THE ELTSET e1                               HAS         32 ELEMENTS", "eltset e1"),
                 ("THE PSET  in  HAS          9 POINTS", "the vertices in region r1")):
        n = r.text.count(t)
        r.test("%s after each of the 5 reads" % w, n >= 5, "%d times" % n)
    r.said("ERROR", 0)


def sk12(r):
    r.said("ERROR", 0)
    for k in range(1, 9):
        for x in "ab":
            near(r, "%d: mesh object %s" % (k, x), "0" + x, "%d%s" % (k, x), 1e-12 if k in (6, 7) else 0)
    for x in "ab":
        near(r, "10: %s of an ascii file of V3.4.0" % x, "0" + x, "10" + x, 1e-12)
        near(r, "11: %s of a binary file of V3.4.0, no region" % x, "0" + x, "11" + x, 1e-12)


def sk13(r):
    for x in "ab":
        near(r, "mesh object %s" % x, "0" + x, "1" + x, 0)
    r.said("ERROR", 0)


def sk14(r):
    r.said("ERROR: dump / lagrit: no mesh object nothere")
    r.said("ERROR: dump / lagrit / file / mesh object or -all- / binary or ascii")
    for f in ("e1", "e2", "e3"):
        r.said("ERROR: read / lagrit: no file %s.lg" % f)
        r.test("%s.lg was not made" % f, not os.path.exists(os.path.join(r.work, f + ".lg")))
    r.said("ERROR: read / lagrit: this is not a file of dump / lagrit: s1.inp")
    r.said("ERROR: read / lagrit: the file is not complete or damaged: cut.lg")
    r.test("LaGriT works on: b is written", len(r.mesh("1b").V) == 27)


CHECK = {"sk%02d" % i: f for i, f in enumerate((sk01, sk02, sk03, sk04, sk05, sk06, sk07, sk08, sk09, sk10, sk11, sk12, sk13, sk14), 1)}


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"sk\d\d_.*\.lgi$", f)):
        name = fn[:-4]
        text = open(os.path.join(work, name + ".out"), errors="replace").read()
        r = Result(work, name[:4], text)
        if "LaGriT successfully completed" not in text:
            r.fails.append("LaGriT did not finish")
        if "MMVERIFY" in text:
            r.fails.append("MMVERIFY: memory was overwritten")
        try:
            CHECK[name[:4]](r)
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
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_stack</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_stack</h1>
<p><b>What it does:</b> stacks surfaces with every option of <code>stack / layers</code>, fills them with <code>stack / fill</code>, and writes
and reads mesh objects with <code>dump / lagrit</code> and <code>read / lagrit</code>. Python works out every elevation, layer type, material and
cell from the surface files and compares. The pictures are cuts at the smallest y: each material has its own color; surfaces are black, buffers red,
refinement layers blue.</p><table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
    for r in res:
        o.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%d</td><td>%s</td></tr>'
                 % (r.name, r.name, r.result, r.result, len(r.rows), E("; ".join(r.fails[:3])) or "-"))
    o.append("</table>")
    for r in res:
        o.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p><div class="row">%s</div>'
                 % (r.name, r.name, r.result, r.result, re.sub(r" (?=[a-g]: )", "<br>", E(r.doc)), "".join(r.pics)))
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
