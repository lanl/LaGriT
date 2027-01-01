"""plclib.py: the plc_check rules and shapes for test_plc_check.

Python 3 standard library only. analyze() works out everything that
compute / plc_check reports, written independently of
src/plc_check_lg.f90 and src/plc_surface_lg.f90: dictionaries of edges,
every pair of vertices compared, and the materials around an edge tested
with a point in the middle of each gap between two triangles. The shapes
of test_cv_check (cvlib.py) are used too.
"""

import math
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)),
                                '..', 'test_cv_check'))
import cvlib as C  # noqa: E402

BEND = 30.0       # degrees: a line that bends by more has a corner


def prism(n, r=1.0, h=1.0, m=1):
    """A closed prism with n sides (m layers of quads, each 2
    triangles) and fans on both ends, outward normals."""
    P = []
    for k in range(m + 1):
        for i in range(n):
            a = 2 * math.pi * i / n
            P.append((r * math.cos(a), r * math.sin(a), h * k / m))
    T = []
    for k in range(m):
        for i in range(n):
            a, b = k * n + i, k * n + (i + 1) % n
            T += [(a, b, b + n), (a, b + n, a + n)]
    P += [(0.0, 0.0, 0.0), (0.0, 0.0, h)]
    lo, hi, t = len(P) - 2, len(P) - 1, m * n
    for i in range(n):
        T += [(lo, (i + 1) % n, i), (hi, t + i, t + (i + 1) % n)]
    return P, T


def unit(v):
    n = math.sqrt(C.dot(v, v))
    return [c / n for c in v] if n > 0 else [0.0, 0.0, 0.0]


def analyze(P, T, c0=None, c1=None, angle=30.0):
    """Everything plc_check should find, as a dictionary. Vertices,
    triangles, patches and lines are counted from 0."""
    lab = c0 is not None
    z = [0] * len(T)
    a0, a1 = (c0, c1) if lab else (z, z)
    out = {}

    # the geometry
    N, flat = [], []
    for t in T:
        a, b, c = (P[k] for k in t)
        n = C.cross(C.sub(b, a), C.sub(c, a))
        big = max(math.dist(a, b), math.dist(b, c), math.dist(c, a)) ** 2
        flat.append(math.sqrt(C.dot(n, n)) < 1e-9 * big)
        N.append(unit(n))
    out['flat'] = sum(flat)
    out['twice'] = len(T) - len({tuple(sorted(t)) for t in T})
    used = sorted({v for t in T for v in t})
    out['unused'] = len(P) - len(used)
    tol = 1e-6 * C.mean_edge(P, T)
    # every pair, in order of x
    q = sorted(used, key=lambda v: P[v])
    same = set()
    for i, v in enumerate(q):
        for w in q[i + 1:]:
            if P[w][0] - P[v][0] > tol:
                break
            if math.dist(P[v], P[w]) <= tol:
                same |= {v, w}
    out['same'] = len(same)

    # the edges
    E = {}
    for i, t in enumerate(T):
        for a in range(3):
            u, v = t[a], t[(a + 1) % 3]
            E.setdefault((min(u, v), max(u, v)), []).append(i)
    num = [len(x) for x in E.values()]
    out['edges'] = (num.count(2), num.count(1), sum(n > 2 for n in num))
    mats = sorted({m for m in a0 + a1 if m > 0}) if lab else []
    nopen = {m: 0 for m in mats}
    opened = set()
    for e, ts in E.items():
        if not lab:
            # three triangles can meet where two regions touch
            if len(ts) == 1:
                opened.add(e)
            continue
        for m in mats:
            if sum((a0[i] == m) != (a1[i] == m) for i in ts) % 2:
                nopen[m] += 1
                opened.add(e)
    out['open'] = opened
    out['nopen'] = nopen
    out['vol'] = {m: x for m, x in C.volumes(P, T, a0, a1).items()
                  if m > 0} if lab else {}

    # the angles around each edge, and the materials in each gap
    def around(e):
        o, w = P[e[0]], P[e[1]]
        d = unit(C.sub(w, o))
        # any two directions across the edge, right-handed with it
        k = min(range(3), key=lambda s: abs(d[s]))
        x = unit(C.cross(d, [float(s == k) for s in range(3)]))
        y = C.cross(d, x)
        S = []
        for i in E[e]:
            r = C.sub(P[sum(T[i]) - e[0] - e[1]], o)
            S.append((math.atan2(C.dot(r, y), C.dot(r, x)), i))
        S.sort()
        gaps = []
        for (a, i), (b, j) in zip(S, S[1:] + S[:1]):
            g = b - a if (a, i) < (b, j) else b - a + 2 * math.pi
            m = a + g / 2                 # the middle of the gap
            p = [math.cos(m) * s + math.sin(m) * t for s, t in zip(x, y)]
            gaps.append((g, a0[i] if C.dot(N[i], p) > 0 else a1[i],
                         a0[j] if C.dot(N[j], p) > 0 else a1[j]))
        return gaps

    out['disagree'] = set()
    out['against'] = set()
    for e, ts in E.items():
        if len(ts) < 2 or any(flat[i] for i in ts):
            continue
        g = around(e)
        if min(x[0] for x in g) < 1e-8:
            continue
        if lab and e not in opened and any(a != b for _, a, b in g):
            out['disagree'].add(e)
    if not lab:
        for e, ts in E.items():
            # both triangles run along the edge the same way
            if len(ts) == 2 and len({(T[i].index(e[1]) - T[i].index(e[0]))
                                     % 3 for i in ts}) == 1:
                out['against'].add(e)

    # feature edges and patches
    cs = math.cos(math.radians(angle)) - 1e-10
    feat, join = {}, []
    for e, ts in E.items():
        ok = len(ts) == 2 and ({a0[ts[0]], a1[ts[0]]} ==
                               {a0[ts[1]], a1[ts[1]]})
        if ok:
            # how much the surface turns: 180 less the angle between
            # the two triangles
            r = [unit(C.cross(C.cross(
                C.sub(P[e[1]], P[e[0]]),
                C.sub(P[sum(T[i]) - e[0] - e[1]], P[e[0]])),
                C.sub(P[e[1]], P[e[0]]))) for i in ts]
            ok = -C.dot(r[0], r[1]) >= cs
        if ok:
            join.append(ts)
        else:
            feat[e] = ts
    patch = C.components(len(T), join)
    out['patch'] = patch
    out['feat'] = {e: (len(ts), math.degrees(min(x[0] for x in around(e))))
                   for e, ts in feat.items()}

    # lines and corners
    L = list(feat)
    at = {}
    for k, e in enumerate(L):
        for v in e:
            at.setdefault(v, []).append(k)
    go, corners = [], {}
    for v, ks in at.items():
        ok = len(ks) == 2
        if ok:
            f, g = (L[k] for k in ks)
            a = unit(C.sub(P[v], P[sum(f) - v]))
            b = unit(C.sub(P[sum(g) - v], P[v]))
            ok = (C.dot(a, b) >= math.cos(math.radians(BEND)) - 1e-10 and
                  sorted(patch[i] for i in feat[f]) ==
                  sorted(patch[i] for i in feat[g]))
        if ok:
            go.append(ks)
        else:
            corners[v] = len(ks)
    out['line'] = dict(zip(L, C.components(len(L), go)))
    out['corners'] = corners
    return out


def same_groups(a, b):
    """a and b split the same things into the same groups."""
    m, n = {}, {}
    return len(a) == len(b) and all(
        m.setdefault(x, y) == y and n.setdefault(y, x) == x
        for x, y in zip(a, b))


def wedge(deg, length=2.0, width=1.5):
    """A closed wedge: two faces that open at deg degrees along the y axis,
    length long, and flat ends. Outward normals."""
    a = math.radians(deg)
    x, z = length * math.cos(a), length * math.sin(a)
    P = [(0.0, 0.0, 0.0), (length, 0.0, 0.0), (x, 0.0, z),
         (0.0, width, 0.0), (length, width, 0.0), (x, width, z)]
    T = [(0, 1, 2), (3, 5, 4), (0, 4, 1), (0, 3, 4), (1, 5, 2), (1, 4, 5),
         (0, 5, 3), (0, 2, 5)]
    return P, T


def pillow(a=0.05):
    """A closed pillow 2 a long: two smooth caps on a rim with only two
    corners, at its tips, where the rim's two lines open at 24 degrees. The
    caps open at 28 degrees. Outward normals."""
    w = a * math.tan(math.radians(12))
    h = w * math.tan(math.radians(14))
    P = [(-a, 0.0, 0.0), (0.0, -w, 0.0), (a, 0.0, 0.0), (0.0, w, 0.0),
         (0.0, 0.0, h), (0.0, 0.0, -h)]
    T = [(i, (i + 1) % 4, 4) for i in range(4)] + \
        [((i + 1) % 4, i, 5) for i in range(4)]
    return P, T


def folded(high=0.12, half=0.002):
    """A ball with a fold: along one edge of its surface a thin fin of four
    triangles stands up, this high, and two times half wide at its foot. It
    is on top of the ball, and runs along y."""
    P, T = C.icosphere(1.0, 3)
    a, b = P[T[0][0]], P[T[0][1]]
    z = unit([x + y for x, y in zip(a, b)])
    y = unit(C.sub(b, a))
    x = C.cross(y, z)
    P = [tuple(C.dot(e, p) for e in (x, y, z)) for p in P]
    a, b, c = T[0]
    k = next(i for i, t in enumerate(T) if i and a in t and b in t)
    d = next(v for v in T[k] if v not in (a, b))
    mid = [(x + y) / 2 for x, y in zip(P[a], P[b])]
    u = C.sub(P[c], P[d])
    u, up = unit(u), unit(mid)
    m, n, top = len(P), len(P) + 1, len(P) + 2
    P = P + [tuple(x + half * y for x, y in zip(mid, u)),
             tuple(x - half * y for x, y in zip(mid, u)),
             tuple(x + high * y for x, y in zip(mid, up))]
    T = [t for i, t in enumerate(T) if i not in (0, k)]
    T += [(m, b, c), (a, m, c), (n, a, d), (b, n, d),
          (a, top, m), (m, top, b), (b, top, n), (n, top, a)]
    return P, T, [0] * len(T), [1] * len(T)
