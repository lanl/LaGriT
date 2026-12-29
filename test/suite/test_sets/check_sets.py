#!/usr/bin/env python3
"""check_sets.py WORKDIR LOGDIR

Judges test_sets (Python 3, standard library only). After every step the
decks write all psets and eltsets to files (stNN_step_NAME.vertexset and
.cellset). The members each set must have are worked out here from the
coordinates and cells of the mesh (stNN_0.inp), and every set of every
step is compared, so a command that changes another set is seen too.

Writes LOGDIR/<deck>.check, LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import math
import os
import re
import struct
import sys

E = html.escape
TOL = 1e-6


# ------------------------------------------------------------ reading
class Mesh:
    """an AVS file: V vertices, C cells (type, vertices from 0), A and B
    the attributes of vertices and cells by name"""

    def __init__(self, fn):
        L = open(fn).read().split("\n")
        n, nc = [int(v) for v in L[0].split()[:2]]
        self.V = [tuple(float(x) for x in l.split()[1:4]) for l in L[1:n + 1]]
        c = [l.split() for l in L[n + 1:n + nc + 1]]
        self.C = [(w[2], [int(i) - 1 for i in w[3:]]) for w in c]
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

    def center(self, c):
        P = [self.V[i] for i in self.C[c][1]]
        return tuple(sum(p[k] for p in P) / len(P) for k in range(3))


def members(fn):
    """name, number and members of a .vertexset or .cellset file"""
    L = open(fn).read().split("\n")
    w = L[1].split()
    I = [int(x) for l in L[2:] for x in l.split()]
    if len(I) != int(w[2]):
        raise ValueError("%s: %s members, but %d in the list" % (fn, w[2], len(I)))
    return w[0], int(w[1]), set(I)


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
    return "\n".join(l.rstrip() for l in text.split("\n") if not l.startswith("#"))


# ------------------------------------------------------------ judging
FACES = {"hex": ((0, 1, 2, 3), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)),
         "prism": ((0, 1, 2), (3, 4, 5), (0, 1, 4, 3), (1, 2, 5, 4), (2, 0, 3, 5)),
         "pyr": ((1, 2, 3, 4), (0, 1, 2), (0, 2, 3), (0, 3, 4), (0, 4, 1)),
         "tet": ((0, 1, 2), (0, 1, 3), (1, 2, 3), (2, 0, 3))}


class Result:
    def __init__(self, work, deck, text):
        self.rows, self.fails, self.pics, self.work, self.id = [], [], [], work, deck
        self.text = said(text)

    def path(self, f):
        return os.path.join(self.work, "%s_%s" % (self.id, f))

    def mesh(self, s):
        return Mesh(self.path(s + ".inp"))

    def test(self, what, ok, note=""):
        self.rows.append((what, note, ok))
        if not ok:
            self.fails.append("%s (%s)" % (what, note) if note else what)

    def said(self, m, n=1):
        k = self.text.count(m)
        self.test("message: " + m, k == n, "%d times" % k)

    def command(self, step):
        """the second command after the comment '# step' of a deck"""
        f = [x for x in os.listdir(self.work) if x.startswith(self.id) and x.endswith(".lgi")][0]
        L = open(os.path.join(self.work, f)).read().split("\n")
        return L[L.index("# " + step) + 2]

    def sets(self, step, want, kind="vertexset", quiet=False, cmd=""):
        """want: name -> members (numbers from 1); all the sets of the step
        must be there, no other, with exactly these members"""
        got = {}
        for f in sorted(os.listdir(self.work)):
            m = re.match(re.escape("%s_%s_" % (self.id, step)) + r"(\w+)\." + kind + "$", f)
            if m:
                got[m.group(1)] = members(os.path.join(self.work, f))[2]
        what = "psets" if kind == "vertexset" else "eltsets"
        if set(got) != set(want):
            self.test("%s: the %s that exist" % (step, what), False,
                      "missing: %s; not expected: %s" % (sorted(set(want) - set(got)), sorted(set(got) - set(want))))
        bad = [n for n in want if n in got and got[n] != want[n]]
        if quiet:       # one line for all the sets of the step
            self.test("%s: %s: all %d %s" % (step, cmd, len(want), what) if cmd else "%s: all %d %s" % (step, len(want), what), not bad, "wrong: " + ", ".join(
                "%s %d instead of %d" % (n, len(got[n]), len(want[n])) for n in bad) if bad else "")
        else:
            for n in want:
                if n in got:
                    self.test("%s: %s %s" % (step, what[:-1], n), n not in bad, "%d members, should be %d, %d different"
                              % (len(got[n]), len(want[n]), len(got[n] ^ want[n])))
        return got


def pts(M, f):
    return {i + 1 for i, p in enumerate(M.V) if f(*p)}


def cells(M, f):
    """cells by their center"""
    return {i + 1 for i in range(len(M.C)) if f(*M.center(i))}


def touch(M, P, how):
    """cells with one vertex, all vertices or all vertices of a face in P"""
    out = set()
    for i, (t, c) in enumerate(M.C):
        k = [v + 1 in P for v in c]
        if any(k) if how == "inclusive" else all(k) if how == "exclusive" else any(all(k[j] for j in f) for f in FACES[t]):
            out.add(i + 1)
    return out


def corner(M, cs):
    """the vertices of cells"""
    return {v + 1 for i in cs for v in M.C[i - 1][1]}


def rtz(x, y, z):
    return math.hypot(x, y), math.degrees(math.atan2(y, x)) % 360, z


def rtp(x, y, z):
    r = math.sqrt(x * x + y * y + z * z)
    return r, math.degrees(math.acos(z / r)) if r else 0, math.degrees(math.atan2(y, x)) % 360


def within(p, a, b):
    return all(u - TOL <= v <= w + TOL for u, v, w in zip(a, p, b))


# ------------------------------------------------------------ pictures
def view(P, w, h):
    """seen from the right, the front and above: place on paper, depth"""
    a, b = math.radians(60), math.radians(22)
    X = lambda p: p[0] * math.cos(a) + p[1] * math.sin(a)
    Y = lambda p: p[2] * math.cos(b) + (p[1] * math.cos(a) - p[0] * math.sin(a)) * math.sin(b)
    Z = lambda p: p[2] * math.sin(b) + (p[0] * math.sin(a) - p[1] * math.cos(a)) * math.cos(b)
    xs, ys = [X(p) for p in P], [Y(p) for p in P]
    s = min((w - 24) / (max(xs) - min(xs) + 1e-9), (h - 42) / (max(ys) - min(ys) + 1e-9))
    x0, y0 = (max(xs) + min(xs)) / 2, (max(ys) + min(ys)) / 2
    return (lambda p: (w / 2 + s * (X(p) - x0), h / 2 + 8 - s * (Y(p) - y0))), Z


def picture(title, M, P=(), C=(), w=200, h=200):
    """the vertices P of a pset, or the cells C of an eltset, in orange"""
    at, Z = view(M.V, w, h)
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%%" height="100%%" fill="#fff"/><text x="8" y="14" font-weight="bold">%s</text>' % E(title)]
    D = []
    F = {}
    for i, (t, c) in enumerate(M.C):
        for f in FACES[t]:
            q = [c[j] for j in f]
            F.setdefault(frozenset(q), []).append((i + 1 in C, q))
    for L in F.values():
        q = [M.V[j] for j in L[0][1]]
        d = sum(Z(p) for p in q) / len(q)
        s = "%s" % " ".join("%.1f,%.1f" % at(p) for p in q)
        if sum(m for m, _ in L) == 1:
            D.append((d, '<polygon points="%s" fill="#f6b26b" stroke="#a65a0a" stroke-width=".7"/>' % s))
        elif len(L) == 1 and not L[0][0]:
            D.append((d if C else -1e9, '<polygon points="%s" fill="none" stroke="#c3cbd4" stroke-width=".6"/>' % s))
    if not C:
        for i, p in enumerate(M.V):
            D.append((Z(p), '<circle cx="%.1f" cy="%.1f" r="%s" fill="%s"/>' % (at(p) + (("3.4", "#d9730d") if i + 1 in P else ("1.5", "#8c959f")))))
    return "".join(o + [s for _, s in sorted(D)]) + "</svg>"


# ------------------------------------------------------------ the decks
def st01(r):
    M = r.mesh("0")
    n = set(range(1, 126))
    s2 = set(range(5, 51, 5))
    box = lambda a, b: pts(M, lambda *p: within(p, a, b))
    out = pts(M, lambda *p: any(c in (0, 4) for c in p))
    W = dict(seq1=n, seq2=s2, seq3={125}, xyz1=box((0, 0, 0), (2, 2, 1)), xyz2=box((1, 1, 2), (3, 3, 4)), xyz3=box((0, 0, 0), (4, 1, 4)) & s2, xyz4=box((1, 0, 0), (2, 4, 4)),
             rtz1=pts(M, lambda x, y, z: math.hypot(x - 2, y - 2) <= 2 + TOL), rtz2=pts(M, lambda *p: within(rtz(*p), (1, 0, 1), (3, 90, 3))),
             rtp1=pts(M, lambda x, y, z: math.dist((x, y, z), (2, 2, 2)) <= 2 + TOL), rtp2=pts(M, lambda *p: within(rtp(*p), (1, 0, 0), (3, 45, 90))),
             att8={7}, att9=set(range(121, 126)), att10={3}, att11=set(range(11, 21)), att12=pts(M, lambda x, y, z: z > 0) & s2,
             imd=set(range(101, 126)), zq=pts(M, lambda x, y, z: x == 4), reg3=pts(M, lambda x, y, z: z <= 2) & s2, mreg3=pts(M, lambda x, y, z: z > 2) & set(range(51, 101)),
             sur1=pts(M, lambda x, y, z: z == 2), sur2=out, sur3=out, sur4=pts(M, lambda x, y, z: z == 2 and 1 <= x <= 3 and 1 <= y <= 3), elt1=corner(M, {1, 2}))
    for i, f in enumerate((lambda z: z == 2, lambda z: z == 2, lambda z: z != 2, lambda z: z < 2, lambda z: z <= 2, lambda z: z > 2, lambda z: z >= 2)):
        W["att%d" % (i + 1)] = {v for v in n if f(M.V[v - 1][2])}
    for a in ("reg", "mreg"):
        W[a + "1"], W[a + "2"] = W["att5"], W["att6"]
    G = r.sets("a", W)
    for a in ("seq2", "xyz1", "xyz2", "rtz1", "rtz2", "rtp1", "rtp2", "att4", "sur1", "elt1"):
        r.pics.append(picture("%s: %d" % (a, len(G[a])), M, P=G[a]))


def st02(r):
    M = r.mesh("0")
    n = set(range(1, 65))
    up, low = cells(M, lambda x, y, z: z > 2), cells(M, lambda x, y, z: z < 2)
    v = {c: 3.0 if c <= 10 else 3.5 if c >= 60 else 2.5 for c in n}
    p1, p2 = pts(M, lambda *p: within(p, (0, 0, 0), (1, 2, 0))), pts(M, lambda *p: within(p, (0, 0, 0), (2, 1, 3)))
    W = dict(vol1=n, vol2=set(), vol3=n, asp1=n, clr1=up, clr2=up, clr3=low, id1={5}, id2={5}, id3=n - {5}, id4=n - {5}, id5=set(range(1, 6)), id6=set(range(60, 65)),
             vec1=set(range(11, 21)), reg1=low, reg2=up, mreg1=low, mreg2=up, inc1=touch(M, p1, "inclusive"), inc2=touch(M, set(range(1, 8)), "inclusive"),
             exc1=touch(M, p2, "exclusive"), fac1=touch(M, p1, "face"), fac2=touch(M, p2, "face"))
    for i, f in enumerate((lambda x: x == 3, lambda x: x == 3, lambda x: x != 3, lambda x: x < 3, lambda x: x <= 3, lambda x: x > 3, lambda x: x >= 3)):
        W["rea%d" % (i + 1)] = {c for c in n if f(v[c])}
    G = r.sets("a", W, "cellset")
    r.sets("a", dict(p1=p1, p2=p2))
    for a in ("clr1", "rea1", "vec1", "inc1", "inc2", "exc1", "fac1", "fac2"):
        r.pics.append(picture("%s: %d" % (a, len(G[a])), M, C=G[a]))


def st03(r):
    M = r.mesh("0")
    n = set(range(1, len(M.C) + 1))
    t = {k: {i + 1 for i, c in enumerate(M.C) if c[0] == k} for k in FACES}
    r.test("the mesh: 8 hexes, 2 prisms, 6 pyramids, 2 tets", [len(t[k]) for k in ("hex", "prism", "pyr", "tet")] == [8, 2, 6, 2])
    p1, p2 = pts(M, lambda *p: within(p, (0, 0, 0), (1, 3, 1))), pts(M, lambda x, y, z: y >= 2)
    W = dict(vol1=t["pyr"] | t["tet"], hex1=t["hex"], hex2=n - t["hex"])
    for a, p in (("1", p1), ("2", p2)):
        for h in ("inclusive", "exclusive", "face"):
            W[h[:3] + a] = touch(M, p, h)
    P = dict(p1=p1, p2=p2, v1=corner(M, W["vol1"]), v2=corner(M, W["hex2"]))
    G = r.sets("a", W, "cellset")
    r.sets("a", P)
    after(r, M, r.mesh("b"), W["vol1"], None, "b", P, W)
    for a in ("hex2", "vol1", "inc1", "exc1", "fac1", "inc2", "exc2", "fac2"):
        r.pics.append(picture("%s: %d" % (a, len(G[a])), M, C=G[a]))


def after(r, M, N, gone, dud, step, P=None, W=None):
    """N must be M without the cells gone and the vertices dud (None: the
    vertices that are then in no cell); the sets P and W go along"""
    keep = [i for i in range(1, len(M.C) + 1) if i not in gone]
    if dud is None:
        dud = set(range(1, len(M.V) + 1)) - corner(M, keep)
    vert = [i for i in range(1, len(M.V) + 1) if i not in dud]
    r.test("%s: the vertices that are left, in the old order" % step, N.V == [M.V[i - 1] for i in vert], "%d, should be %d" % (len(N.V), len(vert)))
    new = {v: i for i, v in enumerate(vert)}
    r.test("%s: the cells that are left" % step, N.C == [(M.C[i - 1][0], [new[v + 1] for v in M.C[i - 1][1]]) for i in keep], "%d, should be %d" % (len(N.C), len(keep)))
    num = {c: i + 1 for i, c in enumerate(keep)}
    if P is not None:
        r.sets(step, {a: {new[v] + 1 for v in s if v in new} for a, s in P.items()}, quiet=True)
        r.sets(step, {a: {num[c] for c in s if c in num} for a, s in W.items()}, "cellset", quiet=True)


def st04(r):
    M = r.mesh("0")
    n = set(range(1, 126))
    p, q = set(range(1, 10)), set(range(5, 21))
    box = pts(M, lambda *v: within(v, (0, 0, 0), (1, 1, 1)))
    z = lambda f: pts(M, lambda x, y, z: f(z))
    W = dict(a={1, 3, 5, 7, 9}, b=box, c=set(), d=set(), e=set(), f=z(lambda z: z == 2), g=set(), h=z(lambda z: z > 2), i=z(lambda z: z > 2), j=z(lambda z: z == 2),
             k=corner(M, {1}), l=p | q, m=p & q, n=n - p, o=n, p=n - p, q=box, r=set(), s=set(), t=set())
    for a, w in W.items():
        G = r.sets(a, dict(x=w, p=p, q=q, none=set(), z={3, 4}), quiet=True, cmd=r.command(a))
        if a in "abjlmn":
            r.pics.append(picture("%s: x has %d" % (a, len(G["x"])), M, P=G["x"]))
    r.said("ERROR - REGION nothere DOES NOT EXIST")
    r.said("ERROR PSET: unknown option wrong")


def st05(r):
    M = r.mesh("0")
    n = set(range(1, 65))
    p = set(range(1, 10))
    f, g, up = set(range(1, 10)), {7}, cells(M, lambda x, y, z: z > 2)
    W = dict(a=set(range(1, 6)), b=set(), c=set(), d=up, e=up, f=touch(M, p, "inclusive"), g=touch(M, p, "exclusive"), h=touch(M, p, "face"), i=set(), j=set(),
             k=f | g, l=f & g, m=n - f, n=n, o=n - f, p=set(), q=set(), r=set())
    for a, w in W.items():
        G = r.sets(a, dict(y=w, f=f, g=g, z={3}), "cellset", quiet=True, cmd=r.command(a))
        if a in "adfm":
            r.pics.append(picture("%s: y has %d" % (a, len(G["y"])), M, C=G["y"]))
    r.said("ERROR - REGION nothere DOES NOT EXIST")
    r.said("ERROR ELTSET: unknown test wrong")
    r.said("ERROR ELTSET: no option and no attribute wrong")


def st06(r):
    M = r.mesh("0")
    n, m = set(range(1, 126)), set(range(1, 65))
    P = {a: {2 * i + 1, 2 * i + 2} for i, a in enumerate("abcd")}
    C = {a: touch(M, {124 - i}, "inclusive") for i, a in enumerate("abcd")}
    P["a"], C["a"] = n - P["b"], m - C["b"]
    r.sets("a", P)
    G = r.sets("a", C, "cellset")
    r.pics += [picture("a: %s = %s" % (k, "not b" if k == "a" else "as before"), M, C=G[k]) for k in "abcd"]
    for S, k in ((P, n), (C, m)):
        del S["b"]
        S["n"], S["c"] = k - S["d"], k - S["c"]
    r.sets("b", P)
    r.sets("b", C, "cellset")
    for S in (P, C):
        S["a"] = S["c"] - S["d"]
    r.sets("c", P)
    r.sets("c", C, "cellset")


def st07(r):
    P = {"p%d" % i: {i} for i in range(1, 65)}
    C = {"e%d" % i: {65 - i} for i in range(1, 65)}
    n, m = set(range(1, 126)), set(range(1, 65))

    def look(s):
        r.sets(s, P, quiet=True)
        r.sets(s, C, "cellset", quiet=True)
    look("a")
    look("b")
    r.said("ERROR - THE NUMBER OF SETS EXCEEDS   64")
    r.said("ERROR - the pset p65 is not made.")
    r.said("ERROR - THE NUMBER OF ELTSETS EXCEEDS   64")
    r.said("ERROR - the eltset e65 is not made.")
    P.update(p5=n - {64}, p6={63, 64}, p7={1}, p64={9, 10})
    C.update(e5=m - {1}, e6={1, 2}, e7={64}, e64={1, 2, 3})
    look("c")
    del P["p3"], C["e3"]
    P["new"], C["new"] = {100, 101}, set(range(60, 65))
    look("d")
    r.said("PSET: THERE ARE 64 PSETS DEFINED", 5)
    r.said("THERE ARE 64 ELTSETS DEFINED", 5)


def records(fn):
    """the records of a Fortran unformatted file"""
    d, k, out = open(fn, "rb").read(), 0, []
    while k < len(d):
        n = struct.unpack("=i", d[k:k + 4])[0]
        out.append(d[k + 4:k + 4 + n])
        k += n + 8
    return out


def st08(r):
    low, some = list(range(1, 26)), list(range(1, 24))
    for f, k, w in (("low.vertexset", ("low", 1), low), ("one.vertexset", ("one", 2), [7]), ("some.cellset", ("some", 1), some), ("all_some.cellset", ("some", 1), some)):
        a, i, s = members(r.path(f))
        r.test("%s: name, number, members" % f, (a, i) == k and s == set(w), "%s %d, %d members" % (a, i, len(s)))
    for f, a, w in (("low_bin.vertexset", "low", low), ("some_bin.cellset", "some", some)):
        R = records(r.path(f))
        num = lambda b: list(struct.unpack("=%dq" % (len(b) // 8), b))
        ok = len(R) == 3 and R[1][:32].decode().strip() == a and num(R[1][32:]) == [1, len(w)] and num(R[2]) == w
        r.test("%s: binary, the same members" % f, ok, "%d records" % len(R))
    for f, k, a, i, w in (("low.zone", "zone", "low", 1, low), ("one.zone", "zone", "one", 42, [7]), ("low.zonn", "zonn", "low", 1, low),
                          ("all_low.zone", "zone", "low", 1, low), ("all_one.zone", "zone", "one", 2, [7])):
        L = [l.split() for l in open(r.path(f)).read().split("\n") if l.split()]
        ok = L[0] == [k] and L[1] == ["%06d" % i, a] and L[2] == ["nnum"] and L[3] == [str(len(w))] and [int(x) for l in L[4:-1] for x in l] == w and L[-1] == ["stop"]
        r.test("%s: %s, number, name, members, stop" % (f, k), ok, " ".join(L[1]))
    r.test("no file for a set that does not exist", not os.path.exists(r.path("nothere.vertexset")))
    T = r.text
    num = lambda s: [int(x) for x in s.split()]
    k = T.index("\npset/low/list")
    m = re.search(r"THE PSET  low  HAS +25 POINTS\n([\d\s]+)", T[k:])
    r.test("pset / low / list prints the 25 vertices", bool(m) and num(m.group(1)) == low)
    m = re.search(r"THE ELTSET some +HAS +23 ELEMENTS\n([\d\s]+)", T[k:])
    r.test("eltset / some / list prints the 23 cells", bool(m) and num(m.group(1)) == some)
    t = T[T.index("\npset/list"):k]
    r.test("pset / list, pset / / list, pset / -all- / list print the names", len(re.findall(r"THERE ARE  2 PSETS DEFINED\n +low +one", t)) == 3)
    r.test("eltset / / list prints the names", len(re.findall(r"THERE ARE  1 ELTSETS DEFINED\n +some", t)) == 1)
    n = len(re.findall(r"ERROR - THE NAME +nothere +DOES NOT EXIST", T))
    r.test("message: the set nothere does not exist", n == 3, "%d times" % n)


def st09(r):
    n, m = set(range(1, 126)), set(range(1, 65))
    k = {1, 2, 3}
    for a in "abcdefghij":
        r.sets(a, dict(x=set(), keep=k), quiet=True)
    for a in "klmnopqr":
        r.sets(a, dict(y=set(), keep=k), "cellset", quiet=True)
    r.sets("s", dict(x=n, keep=k), quiet=True)
    r.sets("s", dict(y=m, keep=k), "cellset", quiet=True)
    for t in ("ERROR PSET: there is no attribute nothere", "ERROR PSET: itetclr is not a vertex attribute", "ERROR PSET: unknown test foo", "ERROR PSET: geom must be xyz, rtz or rtp, not foo",
              "ERROR - SURFACE nothere DOES NOT EXIST", "ERROR PSET: test eq not possible with attribute zic", "ERROR PSET: inter needs from 1 to 64 names of sets", "ERROR PSET: no option after the name x",
              "ERROR ELTSET: no option and no attribute nothere", "ERROR ELTSET: imt is not a cell attribute", "ERROR ELTSET: unknown test foo", "ERROR ELTSET: there is no mregion or region nothere",
              "Error in eltset command - no point set", "ERROR ELTSET: volume needs a number to compare with", "ERROR ELTSET: no option after the name y"):
        r.said(t)
    r.said("ERROR - MREGION nothere DOES NOT EXIST", 3)


def st10(r):
    for a, what in (("a", "a pset"), ("b", "exclusive"), ("c", "inclusive"), ("d", "a range"), ("e", "cells, one twice"), ("f", "an eltset"), ("g", "an empty eltset"),
                    ("h", "womesh"), ("i", "zero_volume"), ("j", "unknown word"), ("k", "unknown 4th word"), ("l", "sparse on hexes")):
        M, D, N = r.mesh(a + "0"), r.mesh(a + "1"), r.mesh(a + "2")
        p = {i + 1 for i in range(125) if within((i % 5, i // 5 % 5, i // 25), (0, 0, 0), (2, 2, 2))}
        gone = {"a": touch(M, p, "exclusive"), "c": touch(M, p, "inclusive"), "d": touch(M, set(range(1, 26)), "exclusive"), "e": {5, 9}, "f": set(range(1, 17))}
        gone["b"] = gone["i"] = gone["a"]
        gone = gone.get(a, set())
        dud = None if a in "abcdefghi" else set()
        want = set(range(1, len(M.V) + 1)) - corner(M, set(range(1, 65)) - gone) if dud is None else set()
        got = {i + 1 for i, t in enumerate(D.A["itp1"]) if t == 21}
        r.test("%s, %s: the vertices marked" % (a, what), got == want, "%d, should be %d" % (len(got), len(want)))
        r.test("%s, %s: the cells go at once, before compress" % (a, what), len(D.C) == 64 - len(gone), "%d left, should be %d" % (len(D.C), 64 - len(gone)))
        after(r, M, N, gone, dud, a)
        q = [M.V[i - 1] for i in range(20, 126, 7) if i not in want]
        have = [N.V[i - 1] for i in sorted(members(r.path(a + ".vertexset"))[2])]
        r.test("%s: the pset q has the same vertices after compress" % a, q == have, "%d, should be %d" % (len(have), len(q)))
        e = [M.center(i - 1) for i in range(1, 17) if i not in gone]
        have = [N.center(i - 1) for i in sorted(members(r.path(a + ".cellset"))[2])]
        r.test("%s: the eltset e has the same cells after compress" % a, e == have, "%d, should be %d" % (len(have), len(e)))
        if a in "acefh":
            r.pics.append(picture("%s: %s" % (a, what), N, C=set(range(1, len(N.C) + 1))))
    r.said("ERROR RMPOINT: unknown option wrong")
    r.said("ERROR RMPOINT: wrong must be exclusive or inclusive")
    r.said("ERROR RMPOINT: sparse needs a mesh of tets")


def volume(M):
    out = []
    for t, c in M.C:
        a, b, d, e = [M.V[i] for i in c]
        u, v, w = [[x - y for x, y in zip(p, a)] for p in (b, d, e)]
        out.append(abs(u[0] * (v[1] * w[2] - v[2] * w[1]) - u[1] * (v[0] * w[2] - v[2] * w[0]) + u[2] * (v[0] * w[1] - v[1] * w[0])) / 6)
    return out


def st11(r):
    M, N = r.mesh("0"), r.mesh("1")
    out = {p for p in M.V if any(c in (0, 4) for c in p)}
    r.test("all vertices on the outside stay", out <= set(N.V), "%d of %d" % (len(out & set(N.V)), len(out)))
    r.test("vertices inside are removed, none is added", set(N.V) < set(M.V), "%d of 27 removed" % (len(M.V) - len(N.V)))
    r.test("the new tets fill the block", abs(sum(volume(N)) - 64) < 1e-9 and set(t for t, _ in N.C) == {"tet"}, "volume %.6f" % sum(volume(N)))
    r.pics += [picture(t, m, P=set(range(1, len(m.V) + 1))) for t, m in (("before: 125", M), ("after: %d" % len(N.V), N))]


def st12(r):
    M, N = r.mesh("0"), r.mesh("1")
    e = max(math.dist(p, q) for p, q in zip(M.V, N.V))
    r.test("no vertex has moved", len(M.V) == len(N.V) and e < 1e-9, "largest distance %.1e" % e)
    r.sets("a", dict(a=pts(M, lambda *p: within(p, (1, 1, 1), (2, 2, 2))), b=set(), c=set(), d=set()))
    r.said("ERROR PSET: geom must be xyz, rtz or rtp, not foo")


def st13(r):
    r.sets("a", {"p%d" % i: {i, i + 1} for i in range(1, 41)}, quiet=True)
    r.sets("a", {"e%d" % i: {65 - i} for i in range(1, 41)}, "cellset", quiet=True)
    r.test("c: p40 in the copy", members(r.path("c.vertexset"))[2] == {40, 41})
    r.test("c: e40 in the copy", members(r.path("c.cellset"))[2] == {25})


def st14(r):
    M = r.mesh("0")
    two = pts(M, lambda x, y, z: z == 2)
    r.test("three vertices at each place on the plane", len(two) == 75, "%d" % len(two))
    r.sets("a", dict(one=set(range(1, len(M.V) + 1)) - two, two=two, low=two & set(range(1, 61))))


def st15(r):
    M = r.mesh("0")
    k = lambda n: pts(M, lambda *p: sum(c in (0, 4) for c in p) == n)
    G = r.sets("a", dict(c1=k(1), c2=k(2), c3=k(3)))
    r.pics += [picture("%s: %d" % (a, len(G[a])), M, P=G[a]) for a in ("c1", "c2", "c3")]


CHECK = {f.__name__: f for f in (st01, st02, st03, st04, st05, st06, st07, st08, st09, st10, st11, st12, st13, st14, st15)}


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"st\d\d_.*\.lgi$", f)):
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
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_sets</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_sets</h1>
<p><b>What it does:</b> makes sets of vertices with <code>pset</code> and of cells with <code>eltset</code> in every way there
is, uses names again, fills all 64 places, and removes vertices and cells with <code>rmpoint</code>. Python works out the members
every set must have and compares, after every command. In the pictures the members of a set are <b style="color:#d9730d">orange</b>;
for <code>rmpoint</code> (st10) the cells that are left.</p><table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
    for r in res:
        o.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%d</td><td>%s</td></tr>'
                 % (r.name, r.name, r.result, r.result, len(r.rows), E("; ".join(r.fails[:3])) or "-"))
    o.append("</table>")
    for r in res:
        o.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p><div class="row">%s</div>'
                 % (r.name, r.name, r.result, r.result, re.sub(r" (?=[a-d]: )", "<br>", E(r.doc)), "".join(r.pics)))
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
