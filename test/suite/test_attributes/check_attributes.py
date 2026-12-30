#!/usr/bin/env python3
"""check_attributes.py WORKDIR LOGDIR

Judges test_attributes (Python 3, standard library only). Each deck ends
with dump / avs; every attribute in that file is computed again here from
the coordinates and the source attributes, with Python's own functions,
and compared:

  reals      equal within 1e-12 of the larger of 1 and the value
  integers   equal
  ERRORs     each message appears exactly once (the lines of the deck that
             LaGriT repeats in its output do not count), and the sink of
             a refused command still holds its old value

A deck PASSES when all its attributes agree, its messages are there, and
LaGriT finished with no MMVERIFY. Writes LOGDIR/<deck>.check,
LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import math
import os
import re
import sys

E = html.escape
TOL = 1e-12
COLORS = ["#0969da", "#cf222e", "#1a7f37", "#8250df", "#bc4c00", "#57606a", "#bf3989", "#1b7c83"]


# ------------------------------------------------------------ reading
class Mesh:
    """an AVS file: V vertices, C cells (type, vertices from 0), and the
    attributes by name: node[name], cell[name] (lists of numbers)"""

    def __init__(self, fn):
        L = open(fn).read().split("\n")
        nn, nc, nnd, ncd = [int(x) for x in L[0].split()[:4]]
        self.V = [tuple(float(x) for x in l.split()[1:4]) for l in L[1:nn + 1]]
        self.x = [v[0] for v in self.V]
        self.C = []
        for l in L[nn + 1:nn + nc + 1]:
            w = l.split()
            self.C.append((w[2], [int(i) - 1 for i in w[3:]]))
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


def printed(text, name):
    """the value cmo / printatt gave for an attribute of length 1"""
    m = re.search(r"cmo/printatt/m/%s\s*\n(?:.*\n)*?\s+1\s+(\S+)" % name, text)
    return float(m.group(1)) if m else None


def nint(v):
    """Fortran's nint: halves go away from zero"""
    return int(math.floor(abs(v) + 0.5)) * (1 if v >= 0 else -1)


# ------------------------------------------------------------ comparing
class Result:
    def __init__(self):
        self.rows, self.fails, self.pics = [], [], []

    def same(self, name, got, want, what):
        """compare one attribute; what: the formula, for the page"""
        if got is None:
            self.fails.append("%s is missing" % name)
            return
        exact = all(isinstance(v, int) for v in want)
        bad = [i for i, (g, w) in enumerate(zip(got, want))
               if (g != w if exact else not abs(g - w) <= TOL * max(1.0, abs(w)))]
        ok = not bad and len(got) == len(want)
        self.rows.append((name, what, len(want), len(bad), ok))
        if not ok:
            i = bad[0] if bad else 0
            self.fails.append("%s: %d of %d wrong, no. %d is %s, should be %s"
                              % (name, len(bad), len(want), i + 1, got[i], want[i]))

    def once(self, text, msg):
        n = said(text).count(msg)
        self.rows.append(("message", msg, 1, abs(n - 1), n == 1))
        if n != 1:
            self.fails.append('"%s" %d times, not once' % (msg, n))


# ------------------------------------------------------------ pictures
def plot(title, xs, curves, w=430, h=230, log=False):
    """curves: (name, expected values, LaGriT's); a line and dots"""
    f = (lambda v: math.log10(v)) if log else (lambda v: v)
    ys = [f(v) for _, e, g in curves for v in e + g if not log or v > 0]
    lo, hi = min(ys), max(ys)
    hi = hi if hi > lo else lo + 1.0
    x0, x1 = min(xs), max(xs)
    X = lambda x: 46 + (x - x0) / (x1 - x0) * (w - 60)
    Y = lambda y: h - 26 - (y - lo) / (hi - lo) * (h - 56)
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%" height="100%" fill="#fff"/>',
         '<text x="8" y="14" font-weight="bold">%s</text>' % E(title),
         '<path d="M46 %d V%d H%d" fill="none" stroke="#8c959f"/>' % (Y(hi), Y(lo), X(x1))]
    for v in (lo, hi):
        o.append('<text x="42" y="%.1f" text-anchor="end">%.4g</text>' % (Y(v) + 4, 10 ** v if log else v))
    for v in (x0, x1):
        o.append('<text x="%.1f" y="%d" text-anchor="middle">%.3g</text>' % (X(v), h - 10, v))
    for k, (name, e, g) in enumerate(curves):
        c = COLORS[k % len(COLORS)]
        pts = [(X(x), Y(f(v))) for x, v in zip(xs, e) if not log or v > 0]
        o.append('<polyline points="%s" fill="none" stroke="%s" stroke-width="1.2"/>' % (" ".join("%.1f,%.1f" % p for p in pts), c))
        o += ['<circle cx="%.1f" cy="%.1f" r="2.4" fill="%s"/>' % (X(x), Y(f(v)), c) for x, v in zip(xs, g) if not log or v > 0]
        o.append('<text x="%d" y="28" fill="%s">%s</text>' % (52 + k * (w - 60) // max(4, len(curves)), c, E(name)))
    return "".join(o) + "</svg>"


def cells(title, M, vals, w=210, h=190):
    """a 2D mesh, each cell colored by its value"""
    x1, y1 = max(v[0] for v in M.V), max(v[1] for v in M.V)
    s = min((w - 20) / x1, (h - 50) / y1)
    lo, hi = min(vals), max(vals)
    o = ['<svg width="%d" height="%d" xmlns="http://www.w3.org/2000/svg" font-family="Helvetica,Arial" font-size="11">' % (w, h),
         '<rect width="100%" height="100%" fill="#fff"/>',
         '<text x="8" y="14" font-weight="bold">%s</text>' % E(title)]
    for (t, ids), v in zip(M.C, vals):
        a = (v - lo) / ((hi - lo) or 1.0)
        rgb = tuple(int(p + a * (q - p)) for p, q in zip((222, 235, 247), (8, 69, 148)))
        o.append('<polygon points="%s" fill="rgb(%d,%d,%d)" stroke="#fff" stroke-width=".5"/>'
                 % ((" ".join("%.1f,%.1f" % (10 + s * M.V[i][0], 22 + s * (y1 - M.V[i][1])) for i in ids),) + rgb))
    o.append('<text x="8" y="%d">%.6g to %.6g</text>' % (h - 8, lo, hi))
    return "".join(o) + "</svg>"


# ------------------------------------------------------------ the decks
def at01(r, M, text, work):
    F = {"sin": math.sin, "cos": math.cos, "tan": math.tan, "ln": math.log, "log10": math.log10,
         "exp": math.exp, "exp10": lambda x: 10.0 ** x}
    want = {n: [f(x) for x in M.x] for n, f in F.items()}
    want["abs"] = [abs(math.cos(x)) for x in M.x]
    for n in want:
        r.same("f_" + n, M.node.get("f_" + n), want[n], "%s(x)" % n if n != "abs" else "abs(cos(x))")
    for title, ns, lg in (("sin, cos, abs(cos)", ("sin", "cos", "abs"), False), ("ln, log10", ("ln", "log10"), False),
                          ("exp, exp10", ("exp", "exp10"), True)):
        r.pics.append(plot(title, M.x, [(n, want[n], M.node["f_" + n]) for n in ns], log=lg))


OPS = {"add": lambda a, b: a + b, "subtract": lambda a, b: a - b, "multiply": lambda a, b: a * b,
       "divide": lambda a, b: a / b, "min": min, "max": max, "power": lambda a, b: a ** b, "floor": max, "ceiling": min}
OPS.update(plus=OPS["add"], minus=OPS["subtract"], sub=OPS["subtract"], times=OPS["multiply"], mult=OPS["multiply"])


def at02(r, M, text, work):
    b = [3.0 - x for x in M.x]
    r.same("b", M.node.get("b"), b, "3 - x")
    for o, f in OPS.items():
        n = [f(x, 1.5) for x in M.x]
        # b is 0 at x = 3: divide leaves the sink at 0
        a = [0.0 if o == "divide" and y == 0 else f(x, y) for x, y in zip(M.x, b)]
        r.same("n_" + o, M.node.get("n_" + o), n, "x %s 1.5" % o)
        r.same("a_" + o, M.node.get("a_" + o), a, "x %s b" % o)
    r.same("p_const", M.node.get("p_const"), [2.0 ** x for x in M.x], "2 power x")
    r.once(text, "WARNING math: divide by zero")
    for o in ("floor", "ceiling"):
        r.pics.append(plot("%s, sink not the source" % o, M.x,
                           [(o + " 1.5", [OPS[o](x, 1.5) for x in M.x], M.node["n_" + o]),
                            (o + " b", [OPS[o](x, y) for x, y in zip(M.x, b)], M.node["a_" + o])]))


def at03(r, M, text, work):
    A = {"i": M.node["ia"], "x": M.node["xa"]}
    B = {"i": M.node["ib"], "x": M.node["xb"]}
    r.same("xa", A["x"], [x + 0.3 for x in M.x], "x + 0.3")
    r.same("xb", B["x"], [x - 5.6 for x in M.x], "x - 5.6")
    for name in M.node:
        m = re.match(r"([ix])([ix])([ix])_(\w+)$", name)
        if not m:
            continue
        sink, p, q, o = m.groups()
        want = []
        for a, b in zip(A[p], B[q]):
            if o == "divide" and sink == p == q == "i":
                want.append(int(math.trunc(a / b)))       # whole numbers: cut off
            else:
                v = OPS[o](a, b)
                want.append(nint(v) if sink == "i" else float(v))
        r.same(name, M.node[name], want, "%s = %s %s %s" % tuple(
            {"i": "integer", "x": "real"}.get(c, c) for c in (sink, p, o, q)))
    fm = lambda a, b: int(math.fmod(a, b))
    r.same("i_modulo", M.node.get("i_modulo"), [fm(a, 5) for a in A["i"]], "ia modulo 5")
    r.same("i_modatt", M.node.get("i_modatt"), [fm(a, b) for a, b in zip(A["i"], B["i"])], "ia modulo ib")
    r.pics.append(plot("integer = real + real, real - real", M.x, [
        ("add", [nint(a + b) for a, b in zip(A["x"], B["x"])], M.node["ixx_add"]),
        ("subtract", [nint(a - b) for a, b in zip(A["x"], B["x"])], M.node["ixx_subtract"])]))


def at04(r, M, text, work):
    x, N = M.x, M.node
    r.same("r_range", N.get("r_range"), [10 * v if i in (1, 4, 7) else 0.0 for i, v in enumerate(x)], "x times 10 at 2, 5, 8")
    r.same("r_pset", N.get("r_pset"), [10 * v if v >= 6 else 0.0 for v in x], "x times 10 where x >= 6")
    r.same("r_other", N.get("r_other"), [6 * v for v in x], "x of the other mesh object (5 x) + x")
    r.same("r_scalar", N.get("r_scalar"), [5.5 * v for v in x], "x times total")
    r.same("total", [printed(text, "total")], [5.5], "sum of x, 55, divided by 10")
    r.same("count", [printed(text, "count")], [42.0], "0 + 42")
    r.pics.append(plot("range, pset, times total", x, [
        ("range", [10 * v if i in (1, 4, 7) else 0.0 for i, v in enumerate(x)], N["r_range"]),
        ("pset", [10 * v if v >= 6 else 0.0 for v in x], N["r_pset"]), ("total", [5.5 * v for v in x], N["r_scalar"])]))


def at05(r, M, text, work):
    N, five = M.node, [5.0] * len(M.x)
    for m in ("ERROR math: unknown operation: sine", "ERROR math: modulo is for integers",
              "ERROR math: a source attribute is too short", "WARNING math: divide by zero, values of the sink not changed:            1",
              "ERROR math: source and sink attributes are not compatible"):
        r.once(text, m)
    for a, w in (("e_op", "math / sine"), ("e_mod", "modulo of reals"), ("e_short", "source of 4 vertices, sink of 11")):
        r.same(a, N.get(a), five, "still 5: " + w)
    w = [5.0 if v == 0 else 5.0 / v for v in M.x]
    r.same("e_zero", N.get("e_zero"), w, "5 / x, 5 where x = 0")
    r.pics.append(plot("5 / x, 5 where x = 0", M.x, [("e_zero", w, N["e_zero"])]))


def at06(r, M, text, work):
    f = [v[0] * v[2] for v in M.V]

    def vol(ids):
        a, b, c, d = [M.V[i] for i in ids]
        u, v, w = [[p[k] - a[k] for k in range(3)] for p in (b, c, d)]
        return abs(u[0] * (v[1] * w[2] - v[2] * w[1]) - u[1] * (v[0] * w[2] - v[2] * w[0])
                   + u[2] * (v[0] * w[1] - v[1] * w[0])) / 6.0
    V = [vol(ids) for _, ids in M.C]
    q = [v * sum(f[i] for i in ids) / 4.0 for v, (_, ids) in zip(V, M.C)]
    cx = [sum(M.V[i][0] for i in ids) / 4.0 for _, ids in M.C]
    r.same("vol", M.cell.get("vol"), V, "volume")
    r.same("r_new", M.cell.get("r_new"), q, "integral of f = x z over the cell")
    r.same("i_cell", M.cell.get("i_cell"), [nint(v) for v in q], "the same, integer")
    r.same("r_cell", M.cell.get("r_cell"), [2 * c * v for c, v in zip(cx, V)], "2 x at the center, times volume")
    # printatt writes 6 digits
    for a, w in (("t_real", "REAL"), ("t_vdouble", "VDOUBLE"), ("t_sum", "math / sum of the cells")):
        got = printed(text, a)
        r.same(a, [None if got is None else round(got / sum(q), 5)], [1.0], "total / Python's total, sink " + w)
    for a, w in (("t_int", "INT"), ("t_vint", "VINT")):
        got = printed(text, a)
        r.same(a, [None if got is None else int(got)], [nint(sum(q))], "total, rounded, sink " + w)


def at07(r, M, text, work):
    W = {"sum": lambda v: float(sum(v)), "avg": lambda v: sum(v) / float(len(v)), "min": min, "max": max}
    for a in "fk":
        src = M.node[a]
        for w, f in W.items():
            r.same("%s_%s" % (a, w), M.cell.get("%s_%s" % (a, w)), [f([src[i] for i in ids]) for _, ids in M.C],
                   "%snode of %s (%s)" % (w, a, "real" if a == "f" else "integer"))
    for w in W:
        r.pics.append(cells("%snode of f" % w, M, M.cell["f_%s" % w]))


def at08(r, M, text, work):
    N, n = M.node, len(M.x)
    a, b = N["a"], N["b"]
    up = sorted(range(n), key=lambda i: a[i])
    rank = [0] * n
    for k, i in enumerate(up):
        rank[i] = k + 1
    r.same("ix_up", N.get("ix_up"), [i + 1 for i in up], "index of a, ascending")
    r.same("ix_down", N.get("ix_down"), [i + 1 for i in reversed(up)], "index of a, descending")
    r.same("rk_up", N.get("rk_up"), rank, "rank of a, ascending")
    r.same("rk_down", N.get("rk_down"), [n + 1 - k for k in rank], "rank of a, descending")
    vals = sorted(set(b))
    r.same("bn_up", N.get("bn_up"), [vals.index(v) + 1 for v in b], "bin of b (0 many times), ascending")
    r.same("bn_down", N.get("bn_down"), [len(vals) - vals.index(v) for v in b], "bin of b, descending")
    r.same("ix_two", N.get("ix_two"), [i + 1 for i in sorted(range(n), key=lambda i: (b[i], a[i]))], "index of b, then a")
    r.same("ikey_a", N.get("ikey_a"), [i + 1 for i in up], "no key name given: ikey_a")
    O = Mesh(os.path.join(work, "at08_order.inp"))
    r.same("a, reordered", O.node.get("a"), sorted(a), "a in order after reorder")
    r.pics.append(plot("a before and after reorder", M.x, [("before", a, a), ("after", sorted(a), O.node["a"])]))


def at09(r, M, text, work):
    N = M.node
    inside = [x <= 3.0 + 1e-9 for x in M.x]
    fn = {"lin": (lambda v: v, lambda v: v), "log": (math.log, math.exp), "asinh": (math.asinh, math.sinh)}

    def between(x, k):
        i = min(2, int(x + 1e-9))
        g, inv = fn[k]
        t = x - i
        return inv(g(10.0 ** i) * (1 - t) + g(10.0 ** (i + 1)) * t)
    # a point on a vertex or edge is found within a tolerance: compare to 1e-9
    def close(name, want, what):
        got = N.get(name)
        got = got and [w if abs(g - w) <= 1e-9 * abs(w) else g for g, w in zip(got, want)]
        r.same(name, got, want, what)
    E3 = {k: [between(x, k) if i else 1001.0 for x, i in zip(M.x, inside)] for k in fn}
    for k in fn:
        close("g_" + k, E3[k], "function %s; outside: largest value + 1" % {"lin": "linear"}.get(k, k))
    close("g_plus", E3["lin"], "plus1")
    close("g_num", [v if i else -7.0 for v, i in zip(E3["lin"], inside)], "-7 outside")
    close("g_near", [v if i else 1000.0 for v, i in zip(E3["lin"], inside)], "nearest f outside")
    tie = lambda x, up: 10.0 ** min(3, math.floor(x + 0.5 + (1e-9 if up else -1e-9)))
    close("g_tmin", [tie(x, False) for x in M.x], "nearest vertex, the smaller of two")
    close("g_tmax", [tie(x, True) for x in M.x], "nearest vertex, the larger of two")
    close("g_vlog", [math.log(tie(x, True)) for x in M.x], "voronoi with log: the logarithm is stored")
    r.same("g_bad", N.get("g_bad"), [5.0] * len(M.x), "still 5: unknown option")
    r.once(text, "ERROR interpolate: unknown option: tiemx")
    r.same("el_gtg", [len(re.findall(p, text)) for p in (r"\n *el_gtg +\d", "cannot attribute el_gtg", "cannot attribute pt_gtg")], [1, 1, 1],
           "keepatt keeps the search attribute el_gtg; the next interpolate without keepatt deletes it")
    r.pics.append(plot("f = 1, 10, 100, 1000 at x = 0 to 3 (log axis)", M.x,
                       [(k, E3[k], N["g_" + k]) for k in fn], log=True))
    r.pics.append(plot("voronoi, ties (log axis)", M.x, [("tiemin", [tie(x, False) for x in M.x], N["g_tmin"]),
                                                          ("tiemax", [tie(x, True) for x in M.x], N["g_tmax"])], log=True))


def at10(r, M, text, work):
    N = M.node
    rad = [math.sqrt(sum(c * c for c in p)) for p in M.V]
    cyl = [math.hypot(p[0], p[1]) for p in M.V]
    az = [math.atan2(p[1], p[0]) % (2 * math.pi) for p in M.V]
    pol = [math.acos(p[2] / q) for p, q in zip(M.V, rad)]

    def near(name, want, what):
        # angle3v snaps to 1e-10 at the axes
        got = N.get(name)
        got = got and [w if abs(g - w) <= 1e-9 else g for g, w in zip(got, want)]
        r.same(name, got, want, what)
    for names, what in ((("c_r", "c_phi", "c_theta"), "default name"), (("q1", "q2", "q3"), "name given")):
        near(names[0], rad, "xyz_rtp, radius, " + what)
        near(names[1], az, "xyz_rtp, phi: angle in the xy plane, " + what)
        near(names[2], pol, "xyz_rtp, theta: angle from the z axis, " + what)
    near("t1", cyl, "xyz_rtz, radius")
    near("t2", az, "xyz_rtz, theta: angle in the xy plane")
    near("t3", [p[2] for p in M.V], "xyz_rtz, z")
    k = list(range(len(M.V)))
    r.pics.append(plot("xyz_rtp, by vertex number", k, [("phi", az, N["q2"]), ("theta", pol, N["q3"])]))


def refused(text):
    """the ERRORs about an attribute of the wrong kind, in order:
    keyword, what it needs, attribute, what that is"""
    return re.findall(r"ADDATT error: (\S+) needs (\S+ / \S+ / \S+)\s*\n\s*but attribute (\S+) is (\S+ / \S+ / \S+)",
                      said(text))


def at11(r, M, text, work):
    got = refused(text)
    V, C = "VDOUBLE / scalar / nnodes", "VDOUBLE / scalar / nelements"
    IV, IC = "VINT / scalar / nnodes", "VINT / scalar / nelements"
    VC = "VDOUBLE / vector / nelements"
    want = [(k, C, "v7", V) for k in "volume ang_mind ang_minr ang_maxd ang_maxr ang_mind_solid ang_minr_solid "
            "ang_maxd_solid ang_maxr_solid circumradius".split()]
    want += [("volume", C, "ic7", IC), ("volume", C, "vec", VC), ("volume", C, "v7", V)]
    want += [(k, V, "c7", C) for k in "voronoi_volume hybrid_volume edge_lengths_min edge_lengths_max edge_lengths_mean".split()]
    want += [("edge_connections", IV, "v7", V), ("node_num_diff", IV, "ic7", IC), ("sumnode", C, "v7", V),
             ("avgnode", C, "ic7", IC), ("minnode", C, "ic7", IC), ("maxnode", IC, "c7", C),
             ("voronoi", C, "v7", V), ("median", C, "ic7", IC), ("voronoi", C, "v7", V),
             ("xyz_rtp", V, "c7", C), ("xyz_rtz", V, "iv7", IV), ("scalar", VC, "c7", C), ("scalar", C, "v7", V),
             ("vector", C, "v7", V), ("vector", C, "ic7", IC), ("vector", VC, "c7", C)]
    for i, w in enumerate(want):
        ok = i < len(got) and got[i] == w
        r.rows.append(("message %d" % (i + 1), "%s needs %s, but %s is %s" % w, 1, 0 if ok else 1, ok))
        if not ok:
            r.fails.append("message %d is %s, not %s" % (i + 1, got[i] if i < len(got) else "missing", w))
    if len(got) != len(want):
        r.fails.append("%d messages, not %d" % (len(got), len(want)))
    r.once(text, "vector needs an attribute that is not there: none")
    r.once(text, "voronoi needs 3 attributes, got:     5")
    nn, nc = len(M.V), len(M.C)
    r.same("v7", M.node.get("v7"), [7.0] * nn, "still 7")
    r.same("iv7", M.node.get("iv7"), [7] * nn, "still 7")
    r.same("c7", M.cell.get("c7"), [7.0] * nc, "still 7")
    r.same("ic7", M.cell.get("ic7"), [7] * nc, "still 7")
    made = [a for a in list(M.node) + list(M.cell) if re.match(r"n\d", a)]
    r.rows.append(("n1 to n5", "not made", 5, len(made), not made))
    if made:
        r.fails.append("made by a refused command: " + " ".join(made))


def cross(a, b):
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]


def at12(r, M, text, work):
    P = [[[M.V[i][k] - M.V[ids[0]][k] for k in range(3)] for i in ids[1:]] for _, ids in M.C]
    nrm = [[0.5 * c for c in cross(a, b)] for a, b in P]
    area = [math.sqrt(sum(c * c for c in n)) for n in nrm]
    X = [[M.x[i] for i in ids] for _, ids in M.C]
    # the part of each cell near each of its vertices (Voronoi area)
    var = [[0.0] * 3 for _ in M.V]
    for (_, ids), n, ar in zip(M.C, nrm, area):
        for j in range(3):
            p, q, s = [M.V[ids[(j + k) % 3]] for k in range(3)]
            part = 0.0
            for u, v in ((q, s), (s, q)):
                a, b = [c - d for c, d in zip(p, v)], [c - d for c, d in zip(u, v)]
                side = sum((c - d) ** 2 for c, d in zip(p, u))
                part += side * sum(c * d for c, d in zip(a, b)) / (2.0 * ar) / 8.0
            for k in range(3):
                var[ids[j]][k] += part * n[k] / ar
    # each cell is a right triangle: the center of its circle is the
    # middle of the longest side
    mid, rad, ang = [], [], []
    for _, ids in M.C:
        p = [M.V[i] for i in ids]
        d, i, j = max((math.dist(p[i], p[j]), i, j) for i in range(3) for j in range(i))
        o = p[3 - i - j]
        mid.append([(a + b) / 2 for a, b in zip(p[i], p[j])])
        rad.append(d / 2)
        ang.append(math.degrees(math.asin(min(math.dist(p[i], o), math.dist(p[j], o)) / d)))
    near = [set() for _ in M.V]
    for _, ids in M.C:
        for i in ids:
            near[i] |= set(ids) - {i}
    want = {"a": (area, "area"), "r": (rad, "circumradius"), "g": (ang, "ang_mind"),
            "e": ([max(math.dist(M.V[i], M.V[j]) for j in near[i]) for i in range(len(M.V))], "edge_lengths_max"),
            "b": ([sum(v) / 3.0 for v in X], "avgnode of x"), "x": ([max(v) for v in X], "maxnode of x"),
            "k": ([len(q) for q in near], "edge_connections")}
    for k in range(3):
        c = str(k + 1)
        want["o" + c] = ([v[k] for v in mid], "voronoi, " + "xyz"[k])
        want["m" + c] = ([sum(M.V[i][k] for i in ids) / 3.0 for _, ids in M.C], "median, " + "xyz"[k])
        want["w" + c] = ([v[k] for v in var], "voronoi_varea, " + "xyz"[k])
        want["s" + c] = ([v[k] for v in nrm], "area_normal, then scalar, " + "xyz"[k])
    want["t1"] = ([math.hypot(p[0], p[1]) for p in M.V], "xyz_rtz, radius")
    want["t2"] = ([math.atan2(p[1], p[0]) for p in M.V], "xyz_rtz, angle")
    want["t3"] = ([p[2] for p in M.V], "xyz_rtz, z")
    for a, (w, what) in want.items():
        for q, words in (("new", "new attribute"), ("old", "was there already")):
            n = a + "_" + q
            g = M.node.get(n, M.cell.get(n))
            # angle3v snaps to 1e-10, the angles come from acos
            if g and a in ("t2", "g"):
                g = [y if abs(x - y) <= 1e-9 else x for x, y in zip(g, w)]
            r.same(n, g, w, what + ": " + words + (", filled twice" if a[0] + q == "wnew" else ""))
    for k in range(3):
        r.same("u%d" % (k + 1), M.cell.get("u%d" % (k + 1)), want["s%d" % (k + 1)][0],
               "vector into a vector that is there, then scalar, " + "xyz"[k])
    V, C = "VDOUBLE / scalar / nnodes", "VDOUBLE / scalar / nelements"
    VV, VC = "VDOUBLE / vector / nnodes", "VDOUBLE / vector / nelements"
    want = [("area", C, "v7", V), ("area_normal", VC, "vn", VV), ("unit_area_normal", VC, "c7", C), ("voronoi_varea", V, "c7", C)]
    got = refused(text)
    r.rows.append(("messages", "; ".join("%s refuses %s" % (w[0], w[2]) for w in want), 4, 0 if got == want else 1, got == want))
    if got != want:
        r.fails.append("messages are %s" % got)
    r.same("v7", M.node.get("v7"), [7.0] * len(M.V), "still 7")
    r.same("c7", M.cell.get("c7"), [7.0] * len(M.C), "still 7")
    i = list(range(len(M.V)))
    r.pics.append(plot("voronoi_varea z, filled twice, by vertex number", i, [("w3_new", [v[2] for v in var], M.node["w3_new"])]))


def at13(r, M, text, work):
    # sum of the normals of the cells at a vertex, times the angle there
    # or the area, made a unit vector
    A, S = [[0.0] * 3 for _ in M.V], [[0.0] * 3 for _ in M.V]
    for _, ids in M.C:
        p = [M.V[i] for i in ids]
        n = cross([b - a for a, b in zip(p[0], p[1])], [b - a for a, b in zip(p[0], p[2])])
        size = math.sqrt(sum(c * c for c in n))
        for j in range(3):
            u, v = [[b - a for a, b in zip(p[j], p[(j + k) % 3])] for k in (1, 2)]
            ang = math.atan2(size, sum(a * b for a, b in zip(u, v)))
            for k in range(3):
                A[ids[j]][k] += ang * n[k] / size
                S[ids[j]][k] += n[k]
    unit = lambda v: [c / math.sqrt(sum(d * d for d in v)) for c in v]
    A, S = [unit(v) for v in A], [unit(v) for v in S]
    for k in range(3):
        c = "xyz"[k]
        r.same("ga%d" % (k + 1), M.node.get("ga%d" % (k + 1)), [v[k] for v in A], "synth_normal_angle, " + c)
        r.same("%s_n_norm" % c, M.node.get("%s_n_norm" % c), [v[k] for v in S], "synth_normal_area, " + c)
    z = [[M.V[i][2] for i in ids] for _, ids in M.C]
    for a, f, w in (("b_avg", lambda v: sum(v) / 3.0, "avgnodes"), ("b_sum", sum, "sumnodes"),
                    ("b_min", min, "minnodes"), ("b_max", max, "maxnodes")):
        r.same(a, M.cell.get(a), [f(v) for v in z], w + " of z")
    B = Mesh(os.path.join(work, "at13_b.inp"))
    r.same("x_n_norm", B.node.get("x_n_norm"), [7] * len(B.V), "integer attribute, still 7")
    r.once(text, "but attribute x_n_norm is VINT / scalar / nnodes")
    i = list(range(len(M.V)))
    r.pics.append(plot("synth_normal_angle, by vertex number", i,
                       [("x", [v[0] for v in A], M.node["ga1"]), ("z", [v[2] for v in A], M.node["ga3"])]))
    r.pics.append(plot("synth_normal_area, by vertex number", i,
                       [("x", [v[0] for v in S], M.node["x_n_norm"]), ("z", [v[2] for v in S], M.node["z_n_norm"])]))


CHECK = {n: globals()[n] for n in ["at%02d" % i for i in range(1, 14)]}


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


def main(work, logdir):
    res = []
    for fn in sorted(f for f in os.listdir(work) if re.match(r"at\d\d_.*\.lgi$", f)):
        name = fn[:-4]
        r = Result()
        text = open(os.path.join(work, name + ".out"), errors="replace").read()
        if "LaGriT successfully completed" not in text:
            r.fails.append("LaGriT did not finish")
        if "MMVERIFY" in text:
            r.fails.append("MMVERIFY: memory was overwritten")
        try:
            CHECK[name[:4]](r, Mesh(os.path.join(work, name[:4] + ".inp")), text, work)
        except (OSError, KeyError, ValueError, IndexError, TypeError) as e:
            r.fails.append("cannot judge: %s %s" % (type(e).__name__, e))
        r.name, r.doc, r.result = name, doc(os.path.join(work, fn)), "FAIL" if r.fails else "PASS"
        res.append(r)
        print("  %-4s  %s%s" % (r.result, name, ("  " + "; ".join(r.fails[:3])) if r.fails else ""))
        with open(os.path.join(logdir, name + ".check"), "w") as f:
            f.write("result %s\n" % r.result)
            f.writelines("%s %s: %d wrong of %d\n" % (a, w, b, n) for a, w, n, b, _ in r.rows)
            f.writelines("fail %s\n" % x for x in r.fails)
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (r.name, r.result) for r in res)
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>test_attributes</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px;margin:8px 0}td,th{border-bottom:1px solid #d0d7de;
padding:3px 8px;text-align:left}.PASS{color:#1a7f37;font-weight:bold}.FAIL{color:#cf222e;font-weight:bold}.row{display:flex;flex-wrap:wrap;gap:10px}
svg{border:1px solid #d0d7de;border-radius:6px}</style></head><body><h1>test_attributes</h1>
<p><b>What it does:</b> small meshes on which <code>math</code>, the keywords of <code>cmo / addatt</code>,
<code>sort</code> and <code>interpolate</code> fill attributes. Python computes every value again from the coordinates and
the source attributes, and compares. In the pictures the line is Python's value and the dots are LaGriT's: the dots must
lie on the line.</p><table><tr><th>deck</th><th>result</th><th>attributes and messages</th><th>what failed</th></tr>"""]
    for r in res:
        o.append('<tr><td><a href="#%s">%s</a></td><td class="%s">%s</td><td>%d</td><td>%s</td></tr>'
                 % (r.name, r.name, r.result, r.result, len(r.rows), E("; ".join(r.fails[:3])) or "-"))
    o.append("</table>")
    for r in res:
        o.append('<h2 id="%s">%s <span class="%s">%s</span></h2><p>%s</p><div class="row">%s</div>'
                 % (r.name, r.name, r.result, r.result, E(r.doc), "".join(r.pics)))
        o.append("<table><tr><th>attribute</th><th>must be</th><th>values</th><th>wrong</th></tr>")
        o += ['<tr><td>%s</td><td>%s</td><td>%d</td><td class="%s">%d</td></tr>' % (E(a), E(w), n, "PASS" if k else "FAIL", b)
              for a, w, n, b, k in r.rows]
        o.append("</table>")
    npass = sum(r.result == "PASS" for r in res)
    with open(os.path.join(logdir, "summary.html"), "w") as f:
        f.write("\n".join(o) + "</body></html>\n")
    print("\npassed %d   failed %d" % (npass, len(res) - npass))
    return 0 if npass == len(res) and res else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1], sys.argv[2]))
