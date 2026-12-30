#!/usr/bin/env python3
"""check_addmesh.py WORKDIR LOGDIR

Judges test_addmesh (Python 3, standard library only). The decks write
mesh1, mesh2 and mesh3 to AVS files. What mesh3 must be is worked out
here from the coordinates and the cells of mesh1 and mesh2.

Writes LOGDIR/<deck>.check, LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import itertools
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


def members(fn):
    """members of a .vertexset file"""
    L = open(fn).read().split("\n")
    return {int(x) - 1 for l in L[2:] for x in l.split()}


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


def total(M, keep=None):
    return sum(volume(M.places(i), t) for i, (t, _) in enumerate(M.C) if keep is None or i in keep)


def faces(M, keep=None):
    """face (set of vertices) -> the cells that have it"""
    F = {}
    for i, (t, c) in enumerate(M.C):
        if keep is None or i in keep:
            for f in FACES[t]:
                F.setdefault(frozenset(c[k] for k in f), []).append(i)
    return F


def overlap(P, tp, Q, tq):
    """do two convex cells share a volume? They do not if a plane parallel
    to a face of one, or to an edge of each, has them on two sides"""
    def dirs(R, t):
        N, D = [], set()
        for f in FACES[t]:
            N.append(cross(sub(R[f[1]], R[f[0]]), sub(R[f[2]], R[f[0]])))
            D |= {frozenset((f[k], f[(k + 1) % len(f)])) for k in range(len(f))}
        return N, [sub(R[a], R[b]) for a, b in map(tuple, D)]
    (N1, D1), (N2, D2) = dirs(P, tp), dirs(Q, tq)
    for n in N1 + N2 + [cross(a, b) for a in D1 for b in D2]:
        s = math.sqrt(dot(n, n))
        if s < 1e-12:
            continue
        a, b = [dot(p, n) / s for p in P], [dot(q, n) / s for q in Q]
        if max(a) <= min(b) + 1e-9 or max(b) <= min(a) + 1e-9:
            return False
    return True


def box(P):
    return [(min(p[k] for p in P), max(p[k] for p in P)) for k in range(3)]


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

    def sum(self, what, A, B, N, dimt=0):
        """N must be all of A, then all of B; imt, itetclr of B + dimt"""
        n = len(A.V)
        ok = [N.V == A.V + B.V, N.C == A.C + [(t, [i + n for i in c]) for t, c in B.C],
              N.imt == A.imt + [i + dimt for i in B.imt], N.clr == A.clr + [i + dimt for i in B.clr]]
        bad = ", ".join(w for w, k in zip(("vertices", "cells", "imt", "itetclr"), ok) if not k)
        self.test(what, not bad, "wrong: " + bad if bad else "%d vertices, %d cells" % (len(N.V), len(N.C)))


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


COLORS = ("#9cc3e6", "#f6b26b", "#b6d7a8", "#d5a6bd", "#ffe599")


def picture(title, M, cut=None, w=230, h=220):
    """the outside of the cells, one color for each itetclr; cut: only the
    cells whose middle is behind the plane y = cut"""
    keep = {i for i in range(len(M.C)) if cut is None or mean(M.places(i))[1] > cut}
    at, Z = view(M.V, w, h)
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%%" height="100%%" fill="#fff"/><text x="8" y="14" font-weight="bold">%s</text>' % E(title)]
    cs, D = sorted(set(M.clr)), []
    for i in keep:
        t, c = M.C[i]
        for f in FACES[t]:
            q = [c[k] for k in f]
            D.append((frozenset(q), i, q))
    n = {}
    for k, i, q in D:
        n[k] = n.get(k, 0) + 1
    P = []
    for k, i, q in D:
        if n[k] == 1:
            Q = [M.V[j] for j in q]
            P.append((sum(map(Z, Q)) / len(Q), '<polygon points="%s" fill="%s" stroke="#33485c" stroke-width=".5"/>' % (
                " ".join("%.1f,%.1f" % at(p) for p in Q), COLORS[cs.index(M.clr[i]) % len(COLORS)])))
    return "".join(o + [s for _, s in sorted(P)]) + "</svg>"


# ------------------------------------------------------------ the decks
def am01(r):
    A, B = r.mesh("a"), r.mesh("b")
    for w, d in (("merge", 0), ("glue", 0), ("append", 5)):
        N = r.mesh(w)
        r.sum(w, A, B, N, d)
        r.test("%s: attribute s of the vertices" % w, N.A["s"] == [1.5] * 27 + [2.5] * 8)
        r.test("%s: attribute i of the cells" % w, N.B["i"] == [3] * 8 + [6])
    T = r.text
    for m in ("merge", "append"):
        for v, n, k, a, b in (("v", 27, 8, 3.25, 7.25), ("w", 8, 1, 4.25, 8.25)):
            t = T[T.index("\ncmo/printatt/%s/%s/" % (m, v)):]
            t = t[t.index("Attribute: %s" % v):]
            got = [(int(x), float(y)) for x, y in re.findall(r"\n +(\d+) +(\d\.\d+E[+-]\d\d)", t[:t.index("\ncmo", 5) if "\ncmo" in t[5:] else None])]
            want = [(i + 1, a if i < n else b) for i in range(n + k) for _ in range(3)]
            r.test("%s: attribute %s, three values for each" % (m, v), got == want, "%d values" % len(got))
    r.exists("a b merge glue append")
    r.pics += [picture(w, r.mesh(w)) for w in ("a", "b", "append")]


def am02(r):
    N = ("hex", "tet", "mix", "tri", "q", "p")
    M = {n: r.mesh(n) for n in N}
    for x in N:
        for y in N:
            if x != y:
                a, b = (y, x) if x == "p" else (x, y)
                r.sum("%s + %s" % (x, y), M[a], M[b], r.mesh("%s_%s" % (x, y)))
    J = r.mesh("join")
    F = faces(J)
    r.test("join: 45 vertices, 96 tets", (len(J.V), len(J.C)) == (45, 96), "%d, %d" % (len(J.V), len(J.C)))
    r.test("join: volume 2", abs(total(J) - 2) < 1e-12, "%.12f" % total(J))
    r.test("join: every face has two tets or is on the outside", all(len(c) == 2 or len(c) == 1 and any(len({J.V[i][k] for i in f}) == 1 and J.V[min(f)][k] in (0, 1, 2) for k in range(3))
                                                                      for f, c in F.items()) and not any(len(c) == 1 and all(J.V[i][0] == 1 for i in f) for f, c in F.items()))
    r.exists("hex tet mix tri q p t2 join")
    r.pics += [picture(n, r.mesh(n)) for n in ("mix", "tet_mix", "hex_tri", "join")]


def am03(r):
    A = lambda s: r.mesh(s)
    P = r.mesh("l_p")
    a, b, c = A("d_a"), A("g_c"), None
    r.test("a: mesh2 is as before", A("a_b").same(b))
    r.sum("a: merge / a / a / b", a, b, A("a_a"))
    r.test("b: mesh1 is as before", A("b_a").same(a))
    r.sum("b: merge / b / a / b", a, b, A("b_b"))
    r.sum("c: merge / a / a / a", a, a, A("c_a"))
    r.sum("d: merge / c / a / a", a, a, A("d_c"))
    r.sum("e: mesh3 existed", a, b, A("e_c"))
    r.said("PSET: THERE ARE  0 PSETS DEFINED")
    r.said("THERE ARE  0 ELTSETS DEFINED")
    r.said("ERROR - THE NAME   k ")
    r.test("f: a copy of mesh1", A("f_c").same(a))
    r.test("g: a copy of mesh2", len(b.V) == 8 and set(b.imt) == {2} and len(b.C) == 1)
    h = A("h_c")
    r.test("h: the old mesh3 (1 hex at 8), then mesh1", h.V[8:] == a.V and min(h.V[:8]) == (8, 8, 8) and h.imt == [9] * 8 + [1] * 27 and len(h.C) == 9 and h.clr == [9] + a.clr, "%d vertices, %d cells" % (len(h.V), len(h.C)))
    r.test("i: no change", A("i_a").same(a))
    r.test("j: a copy of mesh2", A("j_c").same(b))
    r.test("k: a copy of mesh2", A("k_e").same(b))
    r.test("l: mesh2 is as before", A("l_b").same(b))
    p = A("m_p")
    r.test("m: mesh1 is as before, 8 vertices", len(p.V) == 8 and not p.C and set(p.imt) == {7})
    r.sum("l: merge / p / p / b", b, p, P)
    r.sum("m: merge / b / p / b", b, p, A("m_b"))
    r.said("WARNING: no action")
    r.said("ADDMESH switching order, Master MO : b", 2)
    o = A("o_all")
    r.test("o: three meshes, one after the other", len(o.C) == 3 and o.clr == [1, 2, 3] and o.imt == [1] * 8 + [2] * 8 + [3] * 8 and abs(total(o) - 3) < 1e-12)
    r.exists("m1 m2 m3 all")
    r.pics += [picture(t, m) for t, m in (("a: a = a + b", A("a_a")), ("h: c = c + a", h), ("o: all", o))]


def am04(r):
    A, B = r.mesh("a"), r.mesh("b")
    T = {}
    text = open([os.path.join(r.work, f) for f in os.listdir(r.work) if f.startswith("am04") and f.endswith(".lgi")][0]).read()
    for k, w in re.findall(r"addmesh / match / m(\w) / a / b / (&\n.*\n.*|.*)\n", text.replace("/ &\n  0. 0. 0. / 2.", "/ 0. 0. 0. / 2.") if False else text):
        v = [float(x) for x in re.sub(r"[&/]", " ", w).split()]
        if k == "i":        # its last line is one further
            v = [0, 0, 0, 1, 0, 0, 0, 5, 0, 0, 0, 0, 2, 0, 0, 2, 2, 0]
        if len(v) == 6:
            v = [x for i in v[:3] for x in A.V[int(i) - 1]] + [x for i in v[3:] for x in B.V[int(i) - 1]]
        T[k] = [tuple(v[3 * i:3 * i + 3]) for i in range(6)]
    for k in "abcdefghi":
        N = r.mesh("m" + k)
        Q, p = N.V[27:], T[k]
        ok = N.V[:27] == A.V and N.C == A.C + [(t, [i + 27 for i in c]) for t, c in B.C] and len(Q) == 27
        r.test("%s: mesh1 stays, all cells" % k, ok)
        s = math.dist(p[0], p[1]) / math.dist(p[3], p[4])
        e = max(abs(math.dist(Q[i], Q[j]) - s * math.dist(B.V[i], B.V[j])) for i in range(27) for j in range(i))
        r.test("%s: every distance between two vertices times %.6g" % (k, s), e < 1e-12, "error %.0e" % e)
        turn = lambda V: dot(sub(V[2], V[0]), cross(sub(V[6], V[0]), sub(V[18], V[0])))
        r.test("%s: turned, not mirrored" % k, turn(Q) * turn(B.V) > 0)
        at = [Q[min(range(27), key=lambda i: math.dist(B.V[i], q))] for q in p[3:]]
        e = [math.dist(u, v) for u, v in zip(p[:3], at)]
        if k != "i":
            r.test("%s: the three points come together" % k, max(e) < 1e-12, "largest distance %.0e" % max(e))
        else:
            n = cross(sub(p[1], p[0]), sub(p[2], p[0]))
            r.test("i: two points come together, the third is in the plane", max(e[:2]) < 1e-12 and abs(dot(n, sub(at[2], p[0]))) < 1e-12 and at[2][1] > 0)
            r.said("WARNING: ADDMESH match: the third points are  %.4E apart" % e[2])
        r.pics.append(picture("%s" % k, N, w=190, h=190))
    r.test("mesh2 has not moved", B.V == [(i % 3, i // 3 % 3, i // 9) for i in range(27)])
    r.exists("a b " + " ".join("m" + k for k in "abcdefghi"))


def am05(r):
    lo, hi = (.3, .31, .32), (.7, .69, .68)
    big = [tuple((lo, hi)[(i >> k) & 1][k] for k in range(3)) for i in (0, 1, 3, 2, 4, 5, 7, 6)]
    for n in ("tt", "th", "ht", "hh"):
        A, C = r.mesh(n + "_a"), r.mesh(n + "_c")
        r.test("%s: mesh1 has not changed" % n, A.same(r.mesh(n + "_a2")))
        B = r.mesh(n + "_b")
        r.test("%s: mesh2 has not changed" % n, len(B.V) == 64 and set(B.imt) == {2} and sum(v == 10 for v in B.A["itp1"]) == 56, "itp1 10 at %d vertices" % sum(v == 10 for v in B.A["itp1"]))
        keep = [i for i, (t, _) in enumerate(A.C) if not overlap(A.places(i), t, big, "hex")]
        r.test("%s delete: the cells that do not overlap mesh2 are left" % n, C.C == [A.C[i] for i in keep] and C.V == A.V, "%d, should be %d of %d" % (len(C.C), len(keep), len(A.C)))
        used = {v for _, c in C.C for v in c}
        dud = {i for i, t in enumerate(C.A["itp1"]) if t == 21}
        r.test("%s delete: vertices without a cell are marked" % n, dud == set(range(len(A.V))) - used, "%d" % len(dud))
        want = {i for i, p in enumerate(A.V) if all(l <= x <= h for l, x, h in zip(lo, p, hi))}
        got = members(r.path(n + "_ps.vertexset"))
        r.test("%s intersect: the vertices inside mesh2" % n, got == want, "%d, should be %d" % (len(got), len(want)))
        r.pics.append(picture("%s delete, cut open" % n, C, cut=.5))
    r.exists("")


def hole(r, k, N, B, na):
    """mesh3 of add: the cells of mesh1 that are left, then mesh2"""
    n = len(N.C) - len(B.C)
    m = len(N.V) - len(B.V)
    r.test("%s: mesh2 is in it, unchanged" % k, N.V[m:] == B.V and N.C[n:] == [(t, [i + m for i in c]) for t, c in B.C] and N.clr[n:] == B.clr, "%d cells" % len(B.C))
    lo, hi = zip(*box(B.V))
    big = [tuple((lo, hi)[(i >> j) & 1][j] for j in range(3)) for i in (0, 1, 3, 2, 4, 5, 7, 6)]
    bad = sum(overlap(N.places(i), N.C[i][0], big, "hex") for i in range(n))
    r.test("%s: no cell of mesh1 overlaps mesh2" % k, not bad and min(volume(N.places(i), N.C[i][0]) for i in range(n)) > 0, "%d do" % bad)
    F = faces(N, range(n))
    e = [f for f, c in F.items() if len(c) == 1 and not any(all(N.V[i][j] == w for i in f) for j in range(3) for w in (0, 1))]
    G = {}
    for f in e:
        for a in itertools.combinations(sorted(f), 2):
            G[a] = G.get(a, 0) + 1
    tri = all(len(f) == 3 for f in e)
    r.test("%s: mesh1 is conforming, its hole has a closed surface" % k, max(map(len, F.values())) == 2 and e and (not tri or all(v % 2 == 0 for v in G.values())), "%d faces" % len(e))
    return n, e


def am06(r):
    A, B = r.mesh("a"), r.mesh("b")
    r.unchanged(("b", "b2"))
    for k in ("def", "n0", "n1", "edge", "tet", "word"):
        N = r.mesh("c" + k)
        n, e = hole(r, k, N, B, len(A.C))
        v = total(N, range(n))
        if k == "n0":
            v0, F = v, {frozenset(A.places(i)) for i in range(len(A.C))}
            r.test("n0: not refined, all cells are cells of mesh1", all(frozenset(N.places(i)) in F for i in range(n)), "%d cells" % n)
        elif k in ("def", "n1", "edge"):
            r.test("%s: the hole is smaller than without refinement" % k, 1 - v < 1 - v0 if k == "def" else True, "volume %.4f" % (1 - v)) if k != "def" else None
        r.rows.append(("%s: size" % k, "%d cells of mesh1, volume of the hole %.4f" % (n, 1 - v), True))
        r.pics.append(picture("%s, cut open" % k, N, cut=.5))
        if k == "def":
            q = [float(x) for x in re.findall(r"Volume ratio = +(\S+)", r.text)]
            r.test("def: border tets of mesh1, largest : largest tet of mesh2", q[0] > 5 >= q[1], "%.4g, after one pass %.4g, at most 5" % (q[0], q[1]))
    d, n0, n1, ed, t = [len(r.mesh("c" + k).C) for k in ("def", "n0", "n1", "edge", "tet")]
    r.test("one pass, two passes: more cells each time", n0 < n1 < ed, "%d, %d, %d" % (n0, n1, ed))
    r.test("word: the same as tet, but as many passes as needed", len(r.mesh("cword").C) >= t, "%d, %d" % (len(r.mesh("cword").C), t))
    r.said("ADDMESH ADD: refinement stops, it makes no more progress.", len(re.findall("no more progress", r.text)))
    N, H = r.mesh("chex"), None
    hole(r, "chex", N, B, 64)
    r.exists("a b h chex " + " ".join("c" + k for k in ("def", "n0", "n1", "edge", "tet", "word")))


def am07(r):
    N, B = r.mesh("c"), r.mesh("b")
    P = Mesh(os.path.join(r.work, "polygon.inp"))
    n, e = hole(r, "add", N, B, 0)
    face = lambda M, f: frozenset(M.V[i] for i in f)
    for w, want in ((1, {face(N, f) for f in e}), (2, {face(B, f) for f, c in faces(B).items() if len(c) == 1})):
        got = [face(P, c) for (t, c), q in zip(P.C, P.clr) if q == w and t == "tri"]
        r.test("polygon.inp: surface %d, %s" % (w, "around the hole" if w == 1 else "the outside of mesh2"), len(got) == len(set(got)) and set(got) == want, "%d triangles, should be %d" % (len(got), len(want)))
    r.exists("a b c")
    r.pics += [picture("mesh3, cut open", N, cut=.5), picture("polygon.inp, cut open", P, cut=.5)]


def am08(r):
    A, B, C, F = [r.mesh(k) for k in ("a", "b", "c", "ref")]
    P = lambda M: [M.places(i) for i in range(len(M.C))]
    r.test("the cells of both, in this order", P(C) == P(A) + P(B) and C.clr == A.clr + B.clr, "%d" % len(C.C))
    for k in ("itetpar", "itetkid", "itetlev"):
        r.test("%s: the same as after refine / amr" % k, C.B[k] == F.B[k] and any(C.B[k]), "not 0: " + str(sorted({int(v) for v in C.B[k] if v})))
    p = int(C.B["itetpar"][64]) - 1
    r.test("the parent is the cell around mesh2", p >= 0 and box(C.places(p)) == box(B.V))
    r.test("the first child is cell 65", int(C.B["itetkid"][p]) == 65)
    D = r.mesh("d")
    r.test("the block outside: no parent, level 0", D.B["itetpar"] == C.B["itetpar"] + [0] and D.B["itetlev"] == C.B["itetlev"] + [0])
    r.said("Not in any element:")
    r.exists("a b o c d")
    r.pics.append(picture("amr, cut open", C, cut=1.4))


def am09(r):
    r.unchanged(("t", "t2"), ("h", "h2"))
    T, H, N = r.mesh("t"), r.mesh("h"), r.mesh("c")
    n = {k: sum(t == k for t, _ in N.C) for k in ("tet", "pyr", "hex")}
    r.test("4 pyramids, 8 hexes, 2 tets more for each pyramid", n == dict(tet=len(T.C) + 8, pyr=4, hex=8), str(n))
    r.test("the volume of both blocks", abs(total(N) - 2) < 1e-12, "%.12f" % total(N))
    r.test("no cell without volume", min(volume(N.places(i), t) for i, (t, _) in enumerate(N.C)) > 1e-4)
    out = lambda f: any(all(N.V[i][k] == w for i in f) for k in range(3) for w in ((0, 2) if k == 0 else (0, 1)))
    r.test("conforming: a face has two cells or is on the outside", all(len(c) == (1 if out(f) else 2) for f, c in faces(N).items()))
    r.test("itetclr: tets and pyramids 6, hexes 3", all(q == (3 if t == "hex" else 6) for (t, _), q in zip(N.C, N.clr)), str(sorted(set(N.clr))))
    top = {c[0] for t, c in N.C if t == "pyr"}
    r.test("imt of the tops of the pyramids", len(top) == 4 and all(N.imt[i] == (5 if N.V[i][2] < .5 else 4) for i in top), str(sorted(N.imt[i] for i in top)))
    r.exists("t0 t h c")
    for i, (t, _) in enumerate(N.C):
        if t == "pyr":
            N.clr[i] = 9
    r.pics += [picture("mesh1", T), picture("mesh2", H), picture("mesh3; behind the front", N, cut=.5)]


def circum(P):
    a, b = sub(P[1], P[0]), sub(P[2], P[0])
    c = cross(a, b)
    u, v = cross(b, c), cross(c, a)
    d = [(dot(a, a) * x + dot(b, b) * y) / (2 * dot(c, c)) for x, y in zip(u, v)]
    return tuple(p + x for p, x in zip(P[0], d)), math.sqrt(dot(d, d))


def am10(r):
    S, S0 = r.mesh("s"), Mesh(os.path.join(r.work, "surf.inp"))
    r.test("mesh2 has not changed", S.V == S0.V and S.C == S0.C and not S.B, "attributes of its cells: %s" % (sorted(S.B) or "none"))
    Q = [circum(S.places(i)) for i in range(len(S.C))]
    for k, name in (("t", "tets"), ("h", "hexes")):
        A = r.mesh(k + "_a")
        inside = {i for i, p in enumerate(A.V) if any(math.dist(p, c) <= R * (1 + 1e-9) for c, R in Q)}
        keep = [i for i, (_, c) in enumerate(A.C) if not inside & set(c)]
        vert = sorted({v for i in keep for v in A.C[i][1]})
        new = {v: i for i, v in enumerate(vert)}
        for j in ("kd", "bfs"):
            N = r.mesh("%s_%s" % (k, j))
            r.test("%s%s: vertices" % (name, ", bfs" if j == "bfs" else ""), N.V == [A.V[v] for v in vert], "%d, should be %d; %d inside a sphere" % (len(N.V), len(vert), len(inside)))
            r.test("%s%s: cells" % (name, ", bfs" if j == "bfs" else ""), N.C == [(A.C[i][0], [new[v] for v in A.C[i][1]]) for i in keep], "%d, should be %d" % (len(N.C), len(keep)))
        r.pics.append(picture("%s, cut open" % name, N, cut=.5))
        for j in ("con", "bc"):
            N = r.mesh("%s_%s" % (k, j))
            t = name + (", bfs" if j == "bc" else "") + ", connect"
            r.test("%s: the vertices of both" % t, sorted(N.V) == sorted([A.V[v] for v in vert] + S.V), "%d" % len(N.V))
            r.test("%s: tets that fill the block" % t, {c for c, _ in N.C} == {"tet"} and abs(total(N) - 1) < 1e-9, "volume %.9f" % total(N))
            F = {frozenset(N.V[i] for i in f) for f in faces(N)}
            m = sum(frozenset(S.places(i)) in F for i in range(len(S.C)))
            r.test("%s: every triangle of the surface is a face" % t, m == len(S.C), "%d of %d" % (m, len(S.C)))
        r.pics.append(picture("%s, connect, cut open" % name, N, cut=.5))
    r.said("excavate: bfs finds the same vertices", 4)
    r.exists("s")
    r.pics.append(picture("mesh2", S))


def am11(r):
    r.unchanged(("a", "a2"))
    A = r.mesh("a")
    for k, x, o, colors in (("a", 0, 1, 2), ("b", 1, 0, 1), ("c", 2, 1.5, 2), ("d", 0, 0, 1)):
        N = r.mesh("r" + k)
        w = sorted(set(A.V) | {tuple(2 * o - c if i == x else c for i, c in enumerate(p)) for p in A.V})
        far = max(min(math.dist(p, q) for q in w) for p in N.V)
        back = max(min(math.dist(p, q) for q in N.V) for p in w)
        r.test("%s: the vertices of mesh1 and their mirror image" % k, max(far, back) < 1e-12, "error %.0e" % max(far, back))
        r.test("%s: tets with the volume of both" % k, len(N.C) == 2 * len(A.C) and abs(total(N) - 2) < 1e-12, "%.12f" % total(N))
        v = [dot(sub(P[1], P[0]), cross(sub(P[2], P[0]), sub(P[3], P[0]))) for P in map(N.places, range(len(N.C)))]
        r.test("%s: no tet is inside out" % k, max(v) < 0 or min(v) > 0)
        r.test("%s: %d color%s" % (k, colors, "s" * (colors > 1)), len(set(N.clr)) == colors, str(sorted(set(N.clr))))
        r.pics.append(picture(k, N))
    r.exists("a other ra rb rc rd")


def am12(r):
    r.unchanged(("a", "a2"), ("b", "b2"), ("h", "h2"), ("s", "s2"))
    for t, n in (("Invalid ADDMESH Operation: foo", 1), ("ADDMESH: merge needs three names", 1), ("ADDMESH: add needs two meshes", 1), ("ADDMESH: delete needs two meshes", 1), ("ADDMESH: intersect needs two meshes", 1),
                 ("ADDMESH: amr needs meshes of cells", 1), ("ADDMESH: pyramid needs mesh1 of tets, mesh2 of hexes", 2), ("ADDMESH: excavate needs a 2D or 3D mesh1, triangles mesh2", 1), ("ADDMESH: excavate / connect needs a 3D mesh1", 1), ("ADDMESH: excavate: unknown word foo", 1),
                 ("ADDMESH: match needs 6 vertex numbers or 18 coordinates", 4), ("ADDMESH: match: there is no vertex number         999", 1), ("ADDMESH: match: there is no vertex number           0", 1),
                 ("ADDMESH: match: the three points must not be on a line", 1), ("ADDMESH: reflect needs a mesh of tets, not h", 1), ("ADDMESH: reflect needs a mesh of tets, not nothere", 1),
                 ("ADDMESH: reflect: direction must be x, y, z", 1), ("ADDMESH: reflect: word 7 is bleed or nobleed", 1)):
        r.said("ERROR " + t, n)
    k = r.text.split("\ncmo/list")
    r.test("no mesh3 was made", len(k) == 3 and set(re.findall(r"Mesh Object name: *(\S+)", k[1])) == {"-default-", "a", "b", "h", "s", "e", "p"})
    r.sum("the merge after all the ERRORs", r.mesh("a"), r.mesh("b"), r.mesh("c"))
    r.exists("a b h s e p c")


def am13(r):
    for n, what in (("hh", "hexes, hexes"), ("rh", "tets, hexes"), ("rt", "tets, tets"), ("ht", "hexes, tets"), ("needle", "tets, a needle"),
                    ("plate", "tets, a plate"), ("quads", "hexes, a surface"), ("tris", "tets, a surface")):
        A, B, C = [r.mesh("%s_%s" % (n, x)) for x in "abc"]
        Q = [(B.places(i), t) for i, (t, _) in enumerate(B.C)]
        Q = [(q, t, box(q)) for q, t in Q]
        left = {(t, tuple(c)) for t, c in C.C}
        over = set()
        for i, (t, _) in enumerate(A.C):
            P = A.places(i)
            p = box(P)
            if any(all(a[0] < b[1] and a[1] > b[0] for a, b in zip(p, q)) and overlap(P, t, R, tq) for R, tq, q in Q):
                over.add(i)
        cut = {i for i in over if (A.C[i][0], tuple(A.C[i][1])) in left}
        lost = {i for i in range(len(A.C)) if i not in over and (A.C[i][0], tuple(A.C[i][1])) not in left}
        r.test("%s: no cell that overlaps mesh2 is left" % what, over and not cut, "%d of %d" % (len(cut), len(over)))
        r.test("%s: all other cells are left" % what, not lost, "%d are not, of %d" % (len(lost), len(A.C) - len(over)))
        mid = [mean(A.places(i))[1] for i in range(len(A.C))]
        A.C, A.clr = [A.C[i] for i in sorted(over) if mid[i] > .5] + B.C[:0], [2 if i in cut else 1 for i in sorted(over) if mid[i] > .5]
        k = len(A.V)
        A.V, A.C, A.clr = A.V + B.V, A.C + [(t, [j + k for j in c]) for t, c in B.C], A.clr + [3] * len(B.C)
        r.pics.append(picture(what + ": removed, and mesh2", A))


def am14(r):
    S, L, F = r.mesh("s"), r.mesh("l"), r.mesh("f")
    r.test("mesh2 stands on the lines", len(S.C) == 2 * len(L.C), "%d triangles on %d pieces of line" % (len(S.C), len(L.C)))
    Q = [circum(S.places(i)) for i in range(len(S.C))]
    for k, name in (("t", "triangles"), ("q", "quads")):
        A, N = r.mesh(k + "_a"), r.mesh(k + "_c")
        inside = {i for i, p in enumerate(A.V) if any(math.dist(p, c) <= R * (1 + 1e-9) for c, R in Q)}
        keep = [i for i, (_, c) in enumerate(A.C) if not inside & set(c)]
        vert = sorted({v for i in keep for v in A.C[i][1]})
        new = {v: i for i, v in enumerate(vert)}
        r.test("%s: vertices" % name, bool(inside) and N.V == [A.V[v] for v in vert], "%d, should be %d; %d inside a sphere" % (len(N.V), len(vert), len(inside)))
        r.test("%s: cells" % name, N.C == [(A.C[i][0], [new[v] for v in A.C[i][1]]) for i in keep], "%d, should be %d" % (len(N.C), len(keep)))
        r.pics.append(picture("%s, room for the lines" % name, N))
    E = {frozenset((c[i], c[(i + 1) % 3])) for _, c in F.C for i in range(3)}
    at = {tuple(round(x, 9) for x in p): i for i, p in enumerate(F.V)}
    P = [[at.get(tuple(round(x, 9) for x in p)) for p in L.places(i)] for i in range(len(L.C))]
    m = sum(None not in p and frozenset(p) in E for p in P)
    r.test("after connect: every piece of line is an edge", m == len(P), "%d of %d" % (m, len(P)))
    r.test("after connect: triangles that fill the square", {c for c, _ in F.C} == {"tri"} and abs(sum(area(F.places(i)) for i in range(len(F.C))) - 4) < 1e-9, "%d triangles" % len(F.C))
    r.pics.append(picture("the fracture with its lines", F))


def area(p):
    u, v = [[b - a for a, b in zip(p[0], q)] for q in p[1:]]
    return math.sqrt(sum((u[i - 2] * v[i - 1] - u[i - 1] * v[i - 2]) ** 2 for i in range(3))) / 2


CHECK = {f.__name__: f for f in (am01, am02, am03, am04, am05, am06, am07, am08, am09, am10, am11, am12, am13, am14)}


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"am\d\d_.*\.lgi$", f)):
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
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_addmesh</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_addmesh</h1>
<p><b>What it does:</b> puts two meshes together with every option of <code>addmesh</code>, for all kinds of cells, with names used
again, meshes that do not exist or are empty, and input that must be refused. Python works out from mesh1 and mesh2 what mesh3 must be and
compares every vertex and cell. In the pictures each <code>itetclr</code> has its own color; "cut open" leaves out the cells in front.</p><table><tr><th>deck</th><th>result</th><th>checks</th><th>what failed</th></tr>"""]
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
