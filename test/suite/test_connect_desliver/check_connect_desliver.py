#!/usr/bin/env python3
"""check_connect_desliver.py WORKDIR LOGDIR

Judges test_connect_desliver (Python 3, standard library only). For
each point set it reads the mesh of connect / exact (desliver on) and
of connect / exact / desliver, 0, and their .stor files, and checks
with exact rational arithmetic where floating point cannot decide:

  desliver on (and desliver, 1e-8)
    - the report line (slivers found, 3-2 and 4-4 flips, left) and the
      tolerance it names
    - every tet positive exactly, every input point in a tet
    - every interior face Delaunay within the tolerance: where the
      vertex across a face is inside the circumsphere exactly, delta/L
      >= -tol, computed exactly (delta, the distance between the two
      circumcenters along the face normal; L, the face's mean edge)
    - the same total volume as desliver, 0, exactly
    - tets = tets with desliver, 0 minus the 3-2 flips
    - no more near-flat tets (|volume| <= 1e-10 L**3) than desliver, 0
    - the .stor files: volumes and common coefficients within 10 x tol
      of the largest; coefficients in only one file (the near ties'
      re-cut diagonals) below 10 x tol of the largest coefficient (a
      face Delaunay only within tol moves a Voronoi vertex by up to
      about tol x the edge length)
    - no slivers found: the mesh is that of desliver, 0
  desliver, 0: no desliver pass; valid; exactly Delaunay
  plain connect / desliver: the message that desliver is for connect /
    exact, and no desliver pass

Writes LOGDIR/<deck>.check, LOGDIR/table.txt and LOGDIR/summary.html.
"""
import html
import json
import os
import re
import sys
from fractions import Fraction as Fr

E = html.escape

# ---- small SVG helpers (standard library only; copied into each checker) ----
def svg_bars(title, labels, series, colors, width=560, height=220, logy=False, unit=""):
    """grouped bar chart: labels on x, series = [(name, [values])]"""
    import math
    E2 = lambda s: str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
    L, R, T, B = 48, 12, 28, 58
    W, H = width - L - R, height - T - B
    vals = [v for _, vs in series for v in vs if v is not None]
    vmax = max([v for v in vals] + [1e-30])
    if logy:
        pos = [v for v in vals if v and v > 0]
        lo = 10 ** math.floor(math.log10(min(pos))) if pos else 1.0
        hi = 10 ** math.ceil(math.log10(vmax)) if vmax > 0 else 10.0
        if hi <= lo: hi = lo * 10
        def Y(v):
            if not v or v <= 0: return T + H
            return T + H - H * (math.log10(v) - math.log10(lo)) / (math.log10(hi) - math.log10(lo))
        ticks = [10 ** k for k in range(int(round(math.log10(lo))), int(round(math.log10(hi))) + 1)]
    else:
        hi = vmax * 1.1 if vmax > 0 else 1.0
        def Y(v): return T + H - H * (v or 0) / hi
        step = 10 ** math.floor(math.log10(hi)) if hi > 0 else 1
        while hi / step > 6: step *= 2
        ticks = [k * step for k in range(0, int(hi / step) + 1)]
    o = ['<svg viewBox="0 0 %d %d" width="%d" style="max-width:100%%;height:auto;font:11px sans-serif">' % (width, height, width),
         '<text x="%d" y="16" font-weight="600">%s</text>' % (L, E2(title))]
    for t in ticks:
        y = Y(t)
        o.append('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#d0d7de"/>' % (L, L + W, y, y))
        o.append('<text x="%d" y="%.1f" text-anchor="end" fill="#57606a">%s</text>' % (L - 4, y + 4, ("%g" % t) + unit))
    n, k = len(labels), len(series)
    gw = W / max(n, 1)
    bw = gw * 0.8 / max(k, 1)
    for i, lab in enumerate(labels):
        for j, (name, vs) in enumerate(series):
            v = vs[i]
            x = L + i * gw + gw * 0.1 + j * bw
            y = Y(v)
            o.append('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"><title>%s: %s</title></rect>'
                     % (x, y, bw - 1, T + H - y, colors[j], E2(name), E2(v)))
        o.append('<text x="%.1f" y="%d" text-anchor="end" transform="rotate(-30 %.1f %d)">%s</text>'
                 % (L + i * gw + gw / 2, T + H + 14, L + i * gw + gw / 2, T + H + 14, E2(lab)))
    for j, (name, _) in enumerate(series):
        o.append('<rect x="%d" y="%d" width="10" height="10" fill="%s"/><text x="%d" y="%d">%s</text>'
                 % (L + W - 150, 6 + 13 * j, colors[j], L + W - 136, 15 + 13 * j, E2(name)))
    o.append("</svg>")
    return "\n".join(o)


def svg_plot2d(title, segs=(), pts=(), circles=(), width=260, height=260, pad=0.08, note=""):
    """segs: [(x1,y1,x2,y2,color,widthpx)], pts: [(x,y,color,rpx,label)],
    circles: [(cx,cy,r,color)]; equal axes, fitted to everything"""
    E2 = lambda s: str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
    xs = [s[0] for s in segs] + [s[2] for s in segs] + [p[0] for p in pts] + \
         [c[0] - c[2] for c in circles] + [c[0] + c[2] for c in circles]
    ys = [s[1] for s in segs] + [s[3] for s in segs] + [p[1] for p in pts] + \
         [c[1] - c[2] for c in circles] + [c[1] + c[2] for c in circles]
    if not xs:
        xs, ys = [0, 1], [0, 1]
    x0, x1, y0, y1 = min(xs), max(xs), min(ys), max(ys)
    span = max(x1 - x0, y1 - y0) or 1.0
    cx, cy = (x0 + x1) / 2, (y0 + y1) / 2
    T = 22
    s = (min(width, height - T) * (1 - 2 * pad)) / span
    def P(x, y):
        return width / 2 + (x - cx) * s, T + (height - T) / 2 - (y - cy) * s
    o = ['<svg viewBox="0 0 %d %d" width="%d" style="max-width:100%%;height:auto;font:10px sans-serif;background:#fff">'
         % (width, height, width), '<text x="4" y="14" font-weight="600">%s</text>' % E2(title)]
    for (x, y, r, col) in circles:
        X, Y = P(x, y)
        o.append('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="none" stroke="%s" stroke-dasharray="3 2"/>' % (X, Y, r * s, col))
    for (xa, ya, xb, yb, col, w) in segs:
        A, B = P(xa, ya), P(xb, yb)
        o.append('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s" stroke-width="%s"/>' % (A[0], A[1], B[0], B[1], col, w))
    for p in pts:
        X, Y = P(p[0], p[1])
        o.append('<circle cx="%.1f" cy="%.1f" r="%s" fill="%s"/>' % (X, Y, p[3], p[2]))
        if len(p) > 4 and p[4]:
            o.append('<text x="%.1f" y="%.1f">%s</text>' % (X + 4, Y - 3, E2(p[4])))
    if note:
        o.append('<text x="4" y="%d" fill="#57606a">%s</text>' % (height - 4, E2(note)))
    o.append("</svg>")
    return "\n".join(o)



def read_avs(fn):
    """vertices, tets (0-based) and each tet's material"""
    with open(fn) as f:
        h = f.readline().split()
        n, ne = int(h[0]), int(h[1])
        X = [tuple(float(v) for v in f.readline().split()[1:4]) for _ in range(n)]
        T, M = [], []
        for _ in range(ne):
            w = f.readline().split()
            T.append(tuple(int(v) - 1 for v in w[3:7]))
            M.append(int(w[1]))
    return X, T, M


def read_stor(path):
    """volumes and the off-diagonal coefficients {(i, j): c}, i < j"""
    t = open(path).read().split("\n")
    nw, neq, n3, nac = [int(v) for v in t[2].split()[:4]]
    ncoef = n3 - neq - 1
    w = " ".join(t[3:]).split()
    p = 0
    vol = [float(v) for v in w[p:p + neq]]
    p += neq
    rp = [int(v) for v in w[p:p + neq + 1]]
    p += neq + 1
    col = [int(v) for v in w[p:p + ncoef]]
    p += ncoef
    ptr = [int(v) for v in w[p:p + ncoef]]
    p += ncoef + neq + 1 + neq
    val = [float(v) for v in w[p:p + nw * nac]]
    c = {}
    for i in range(neq):
        for q in range(rp[i] - neq - 1, rp[i + 1] - neq - 1):
            j = col[q] - 1
            if j > i:
                c[(i, j)] = val[ptr[q] - 1] if ptr[q] > 0 else 0.0
    return vol, c


def det3(m):
    return (m[0][0] * (m[1][1] * m[2][2] - m[1][2] * m[2][1]) - m[0][1] * (m[1][0] * m[2][2] - m[1][2] * m[2][0])
            + m[0][2] * (m[1][0] * m[2][1] - m[1][1] * m[2][0]))


def orient(a, b, c, d):
    return det3([[b[i] - a[i] for i in range(3)], [c[i] - a[i] for i in range(3)], [d[i] - a[i] for i in range(3)]])


def insphere(a, b, c, d, e):
    """> 0 when e is strictly inside the sphere through a, b, c, d"""
    rows = []
    for p in (a, b, c, d):
        w = [p[i] - e[i] for i in range(3)]
        rows.append(w + [w[0] * w[0] + w[1] * w[1] + w[2] * w[2]])
    s = 0
    for j in range(4):
        s += (-1) ** j * rows[0][j] * det3([[rows[r][k] for k in range(4) if k != j] for r in range(1, 4)])
    o = orient(a, b, c, d)
    return 0 if o == 0 else (-s if o > 0 else s)


def circumcenter(P):
    a = P[0]
    rows = [[P[i][j] - a[j] for j in range(3)] for i in (1, 2, 3)]
    rhs = [sum(r[j] * r[j] for j in range(3)) / 2 for r in rows]
    D = det3(rows)
    return [a[c] + det3([[rhs[i] if j == c else rows[i][j] for j in range(3)]
                         for i in range(3)]) / D for c in range(3)]


def delta_l(xf, ta, a, tb, b, f):
    """delta/L of face f between tets ta (apex a) and tb (apex b), exact up
    to the last square root: ta's circumcenter to tb's along the face
    normal pointing from a to b, over the face's mean edge"""
    A, B = circumcenter([xf(i) for i in ta]), circumcenter([xf(i) for i in tb])
    p, q, r = (xf(i) for i in f)
    u = [q[k] - p[k] for k in range(3)]
    v = [r[k] - p[k] for k in range(3)]
    n = [u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0]]
    if sum(n[k] * (xf(b)[k] - xf(a)[k]) for k in range(3)) < 0:
        n = [-x for x in n]
    d = float(sum((B[k] - A[k]) * n[k] for k in range(3))) / float(sum(x * x for x in n)) ** 0.5
    pf, qf, rf = ([float(c) for c in x] for x in (p, q, r))
    dist = lambda x, y: sum((x[k] - y[k]) ** 2 for k in range(3)) ** 0.5
    return d / ((dist(pf, qf) + dist(qf, rf) + dist(rf, pf)) / 3)


def longest(X, t):
    return max(sum((X[a][k] - X[b][k]) ** 2 for k in range(3)) for a in t for b in t) ** 0.5


def check_mesh(X, T, M, n0, tol):
    """exact checks of one mesh; tol None: exactly Delaunay required"""
    XF = {}

    def xf(i):
        if i not in XF:
            XF[i] = tuple(Fr(v) for v in X[i])
        return XF[i]

    vol = [orient(*(X[i] for i in t)) for t in T]
    sgn = 1 if sum(v > 0 for v in vol) >= len(vol) / 2 else -1
    invalid = 0
    total = Fr(0)
    flat = []
    for k, (t, v) in enumerate(zip(T, vol)):
        if abs(v) <= 1e-10 * longest(X, t) ** 3:
            flat.append(k)
        o = orient(*(xf(i) for i in t)) * sgn
        total += o
        if o <= 0:
            invalid += 1
    faces = {}
    for k, t in enumerate(T):
        for j in range(4):
            faces.setdefault(frozenset(t[:j] + t[j + 1:]), []).append((k, t[j]))
    nondel = ties = 0
    worst = 0.0
    for f, L in faces.items():
        if len(L) != 2:
            continue
        (k, a), (k2, b) = L
        P = [X[i] for i in T[k]] + [X[b]]
        h = max(abs(P[i][j] - P[4][j]) for i in range(4) for j in range(3))
        if insphere(*P) < -1e-8 * h ** 5:
            continue
        if insphere(*(xf(i) for i in list(T[k]) + [b])) > 0:
            d = delta_l(xf, T[k], a, T[k2], b, tuple(f))
            worst = min(worst, d)
            if tol is not None and d >= -tol:
                ties += 1
            else:
                nondel += 1
    used = set(i for t in T for i in t)
    return dict(tets=len(T), invalid=invalid, missing=sum(1 for i in range(n0) if i not in used),
                nonDel=nondel, ties=ties, worst=worst, flat=flat, volume=total,
                tetset=set(tuple(sorted(t)) for t in T))


def picture(title, X, T_off, flat_off, T_on, flat_on, mats):
    """oblique view of the points (colored by material), the near-flat
    tets of desliver, 0 in orange and those left by desliver in red"""
    def pr(p):
        return (p[0] + 0.35 * p[2], p[1] + 0.22 * p[2])
    cols = ["#8c959f", "#54aeff", "#4ac26b", "#d4a72c", "#a475f9"]
    pts = [pr(p) + (cols[(m if mats else 0) % len(cols)], 0.9, "") for p, m in zip(X, mats or [0] * len(X))]
    segs = []
    for TT, fl, col, w in ((T_off, flat_off, "#fb8f44", 0.7), (T_on, flat_on, "#cf222e", 1.2)):
        for k in fl[:4000]:
            t = [pr(X[i]) for i in TT[k]]
            for i in range(4):
                for j in range(i + 1, 4):
                    segs.append((t[i][0], t[i][1], t[j][0], t[j][1], col, w))
    note = "orange: %d near-flat tets with desliver, 0; red: %d left by desliver" % (len(flat_off), len(flat_on))
    return svg_plot2d(title, segs, pts, (), 300, 300, pad=0.04, note=note)


def report_line(text):
    m = re.search(r"desliver \(tol\s*([0-9.E+-]+)\):\s*(\d+) slivers", text)
    m2 = re.search(r"removed by flips 3-2\s*(\d+), 4-4\s*(\d+), left\s*(\d+)", text)
    if not (m and m2):
        return None
    return dict(tol=float(m.group(1)), n0=int(m.group(2)), n32=int(m2.group(1)), n44=int(m2.group(2)),
                left=int(m2.group(3)))


def main(work, logdir):
    exp = json.load(open(os.path.join(work, "expect.json")))
    times = {}
    if os.path.isfile(os.path.join(work, "times.txt")):
        for line in open(os.path.join(work, "times.txt")):
            w = line.split()
            if len(w) == 2:
                times[w[0]] = float(w[1])
    meshes, rows, ok_all = {}, [], True

    def mesh(deck):
        if deck not in meshes:
            e = exp[deck]
            fn = os.path.join(work, "out_%s.inp" % deck)
            if not os.path.isfile(fn):
                meshes[deck] = None
            else:
                X, T, M = read_avs(fn)
                meshes[deck] = (X, T, M, check_mesh(X, T, M, e["n"], e["tol"] or None))
        return meshes[deck]

    for deck in sorted(exp):
        e = exp[deck]
        fails, r = [], {}
        out = os.path.join(work, deck + ".out")
        text = open(out, errors="replace").read() if os.path.isfile(out) else ""
        if "LaGriT successfully completed" not in text:
            fails.append("LaGriT did not finish")
        rep = report_line(text)
        off = "cd%s_%s_off" % (deck[2:4], e["set"])
        if e["mode"] == "plain":
            if "desliver is for connect / exact; not done" not in text:
                fails.append("no 'not done' message for plain connect")
            if rep:
                fails.append("desliver ran with plain connect")
        elif e["mode"] == "off":
            if rep:
                fails.append("desliver, 0 still made a desliver pass")
        else:
            if not rep:
                fails.append("no desliver report line")
            elif abs(rep["tol"] - e["tol"]) > 1e-3 * e["tol"]:
                fails.append("tolerance %g reported, %g given" % (rep["tol"], e["tol"]))
        m = mesh(deck)
        if m is None:
            fails.append("no mesh written")
        else:
            X, T, M, c = m
            r.update(tets=c["tets"], invalid=c["invalid"], missing=c["missing"], nonDel=c["nonDel"],
                     ties=c["ties"], worst=c["worst"], flat=len(c["flat"]))
            if c["invalid"]:
                fails.append("%d tets inverted or flat (exactly)" % c["invalid"])
            if c["missing"]:
                fails.append("%d input points in no tet" % c["missing"])
            if e["mode"] != "plain" and c["nonDel"]:
                fails.append("%d faces not Delaunay%s" % (c["nonDel"], " within %g" % e["tol"] if e["tol"] else ""))
        if rep:
            r.update(n0=rep["n0"], n32=rep["n32"], n44=rep["n44"], left=rep["left"])
        if e["mode"] in ("on", "t8") and m is not None and mesh(off) is not None:
            Xo, To, Mo, co = mesh(off)
            X, T, M, c = m
            if c["volume"] != co["volume"]:
                fails.append("total volume differs from desliver, 0 (exactly)")
            if rep and c["tets"] != co["tets"] - rep["n32"]:
                fails.append("%d tets; desliver, 0 has %d and %d 3-2 flips were made"
                             % (c["tets"], co["tets"], rep["n32"]))
            if len(c["flat"]) > len(co["flat"]):
                fails.append("more near-flat tets than desliver, 0 (%d, %d)" % (len(c["flat"]), len(co["flat"])))
            r["flat_off"] = len(co["flat"])
            r["changed"] = len(c["tetset"] - co["tetset"])
            if rep and rep["n0"] == 0 and c["tetset"] != co["tetset"]:
                fails.append("no slivers, but the mesh differs from desliver, 0")
            so, sn = os.path.join(work, "out_%s.stor" % off), os.path.join(work, "out_%s.stor" % deck)
            if os.path.isfile(so) and os.path.isfile(sn):
                vo, cfo = read_stor(so)
                vn, cfn = read_stor(sn)
                vmax = max(abs(v) for v in vo)
                cmax = max(abs(v) for v in cfo.values())
                dv = max(abs(a - b) for a, b in zip(vo, vn)) / vmax if len(vo) == len(vn) else 1.0
                both = [k for k in cfo if k in cfn]
                dc = max([abs(cfo[k] - cfn[k]) for k in both] + [0.0]) / cmax
                one = [abs(cfo[k]) for k in cfo if k not in cfn] + [abs(cfn[k]) for k in cfn if k not in cfo]
                d1 = max(one + [0.0]) / cmax
                r.update(dvol=dv, dcoef=dc, one_sided=len(one), one_max=d1)
                lim = 10 * e["tol"]
                if dv > lim:
                    fails.append("control volumes differ from desliver, 0 by %.2g (relative)" % dv)
                if dc > lim:
                    fails.append("coefficients differ from desliver, 0 by %.2g (relative)" % dc)
                if d1 > lim:
                    fails.append("a coefficient in one file only is %.2g of the largest" % d1)
            else:
                fails.append("no .stor file to compare")
            r["pic"] = picture("%s: %s" % (e["set"], "desliver, 1e-8" if e["mode"] == "t8" else "desliver"),
                               X, To, co["flat"], T, c["flat"], M if e["mats"] else None)
        r["time"] = times.get(deck)
        res = "PASS" if not fails else "FAIL"
        ok_all &= not fails
        with open(os.path.join(logdir, deck + ".check"), "w") as f:
            f.write("result %s\n" % res)
            f.write("".join("%s %s\n" % kv for kv in sorted(r.items()) if kv[0] != "pic"))
            f.writelines("fail %s\n" % x for x in fails)
        rows.append((deck, res, fails, e, r))
        keys = ("tets", "n0", "n32", "n44", "left", "flat", "nonDel", "ties", "invalid", "missing")
        print("  %-4s  %-18s %s%s" % (res, deck, " ".join("%s=%s" % (k, r[k]) for k in keys if k in r),
                                     ("  " + "; ".join(fails)) if fails else ""))
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (d, s) for d, s, _, _, _ in rows)
    write_page(logdir, rows)
    n = sum(s == "PASS" for _, s, _, _, _ in rows)
    print("\npassed %d   failed %d" % (n, len(rows) - n))
    return 0 if ok_all else 1


def write_page(logdir, rows):
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>connect desliver</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1150px;color:#1f2328;background:#fff}
p{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px}td,th{border-bottom:1px solid #d0d7de;
padding:3px 6px;text-align:right;vertical-align:top}td:first-child,th:first-child,td.l{text-align:left}th{background:#f6f8fa}
.PASS{color:#1a7f37;font-weight:600}.FAIL{color:#cf222e;font-weight:600}
details summary{cursor:pointer;color:#0969da;font-size:12px}</style></head><body>
<p style="margin:0 0 8px;font-size:13px"><a href="../../summary.html">&larr; all suites (top-level summary)</a></p>
<h1 style="font-size:20px">connect / exact: the desliver pass</h1>
<p><b>What it does.</b> The exact Delaunay tetrahedralization of points with near ties (four or more points within
round-off of one circle or sphere) holds slivers: tets of volume about 1e-17 of their size, made of four points of one
near-tie group. They are correct for the rounded coordinates, but they give zero-area Voronoi faces and trouble
anything that divides by a tet's volume. <b>connect / exact</b> now removes them after connecting, by 3-2 and 4-4
flips (LaGriT's find3to2 / flip3to2 and find4to4 / flip4to4), only where every new tet is positive in the exact test,
every face it touches stays Delaunay within the tolerance (delta/L &ge; -tol, delta the distance between the two
circumcenters along the face normal, L the face's mean edge) and the faces flipped are interior.
<b>desliver, 0</b> turns
it off; <b>desliver, tol</b> sets the tolerance (default 1e-10). Each point set here is connected both ways and the
two meshes and their .stor files are compared.</p>
<p><b>PASS</b> (desliver on): every tet positive exactly; every input point used; every face Delaunay within the
tolerance (computed exactly); the same total volume as with desliver, 0 (exactly); one tet fewer per 3-2 flip; no
more near-flat tets than with desliver, 0; the control volumes and the coefficients both files have agree to 10 x
tol of the largest, and the coefficients only one file has (the re-cut diagonals of the near ties) are below 10 x
tol of the largest (a face Delaunay only within tol moves a Voronoi vertex by up to about tol x the edge length). <b>desliver, 0</b>: no desliver pass, valid, exactly Delaunay.
Plain <b>connect / desliver</b>: a message that the option is for connect / exact, and nothing done.</p>
<p><i>slivers</i>: near-tie slivers found; <i>3-2</i>, <i>4-4</i>: flips made; <i>left</i>: slivers left (no flip
passed the tests); <i>flat</i>: tets with |volume| &le; 1e-10 L<sup>3</sup> (L the longest edge), counted by the
checker, with desliver, 0 in brackets; <i>ties</i>: faces not Delaunay exactly but within the tolerance; <i>worst</i>:
the smallest delta/L of those; <i>one-sided</i>: .stor coefficients in only one of the two files, and the largest of
them relative to the largest coefficient. The pictures show the points (colored by material for the conforming
Voronoi seeds) in an oblique view, the near-flat tets of desliver, 0 in orange and those desliver left in red.</p>
"""]
    sets = []
    for d, s_, f_, e, r in rows:
        if e["mode"] == "on":
            sets.append((e["set"], r))
    o.append(svg_bars("Slivers found and what became of them (connect / exact)", [s for s, _ in sets],
                      [("3-2 flips", [r.get("n32", 0) for _, r in sets]),
                       ("4-4 flips", [r.get("n44", 0) for _, r in sets]),
                       ("left", [r.get("left", 0) for _, r in sets])],
                      ["#1a7f37", "#0969da", "#cf222e"], width=760, height=240))
    o.append("""<table><tr><th>deck</th><th>result</th><th>points</th><th>tets</th><th>slivers</th><th>3-2</th>
<th>4-4</th><th>left</th><th>flat</th><th>ties</th><th>worst</th><th>one-sided</th><th>seconds</th>
<th class="l">notes</th><th>picture</th></tr>""")
    g = lambda r, k, f="%s": (f % r[k]) if k in r and r[k] is not None else "-"
    for d, s, fails, e, r in rows:
        flat = g(r, "flat") + (" (%d)" % r["flat_off"] if "flat_off" in r else "")
        one = ("%d, %.1e" % (r["one_sided"], r["one_max"])) if "one_sided" in r else "-"
        o.append('<tr><td>%s<details><summary>What it does</summary>%s</details></td><td class="%s">%s</td>'
                 '<td>%d</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td>'
                 '<td>%s</td><td>%s</td><td>%s</td><td class="l">%s</td><td style="min-width:300px">%s</td></tr>'
                 % (E(d), E(e["about"]), s, s, e["n"], g(r, "tets"), g(r, "n0"), g(r, "n32"), g(r, "n44"),
                    g(r, "left"), flat, g(r, "ties"), g(r, "worst", "%.1e") if r.get("ties") else "-", one,
                    g(r, "time", "%.2f"),
                    "".join('<div class="FAIL">%s</div>' % E(x) for x in fails), r.get("pic", "")))
    o.append("</table></body></html>")
    open(os.path.join(logdir, "summary.html"), "w").write("\n".join(o) + "\n")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
