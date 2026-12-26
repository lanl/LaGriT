"""cvlib.py: shapes and the cv_check rules for test_cv_check.

Python 3 standard library only. Used by make_cv_check.py (to write the
input meshes) and check_cv_check.py (to compute what LaGriT should
report). Written independently of src/cv_check_lg.f90: everything here
is brute force over every triangle and line, with no search tree.
"""

import heapq
import math

SHARP = 30.0      # degrees: a turn of more than this is a feature line
MA_ALPHA = 60.0   # degrees: compute / medial_axis's alpha_sharp
REACH = 20.0      # mean edge lengths: no feature is farther than this


# ---- shapes

def voxel_surface(xs, ys, zs, mat):
    """The labeled surface of a model of blocks. xs, ys, zs: the planes
    between blocks; mat(x, y, z): the material at a block's center, 0
    outside. Every block face between two materials becomes 2 triangles.
    Returns points, triangles, itetclr0 (the normal's side), itetclr1;
    the normal points to the smaller number."""
    nx, ny, nz = len(xs) - 1, len(ys) - 1, len(zs) - 1

    def m(i, j, k):
        if not (0 <= i < nx and 0 <= j < ny and 0 <= k < nz):
            return 0
        return mat((xs[i] + xs[i + 1]) / 2, (ys[j] + ys[j + 1]) / 2,
                   (zs[k] + zs[k + 1]) / 2)
    P, at, T, c0, c1 = [], {}, [], [], []

    def pt(i, j, k):
        if (i, j, k) not in at:
            at[i, j, k] = len(P)
            P.append((xs[i], ys[j], zs[k]))
        return at[i, j, k]
    for i in range(nx + 1):
        for j in range(ny + 1):
            for k in range(nz + 1):
                b = m(i, j, k)
                # the block face below (i, j, k) in x, y and z: its 4
                # corners, counterclockwise seen from the + side
                for a, q in (
                        (m(i - 1, j, k), [(0, 0, 0), (0, 1, 0), (0, 1, 1),
                                          (0, 0, 1)]),
                        (m(i, j - 1, k), [(0, 0, 0), (0, 0, 1), (1, 0, 1),
                                          (1, 0, 0)]),
                        (m(i, j, k - 1), [(0, 0, 0), (1, 0, 0), (1, 1, 0),
                                          (0, 1, 0)])):
                    if a == b:
                        continue
                    v = [pt(i + d, j + e, k + f) for d, e, f in q]
                    lo, hi = b, a
                    if a < b:          # the normal turned to a's side
                        v.reverse()
                        lo, hi = a, b
                    for t in ((v[0], v[1], v[2]), (v[0], v[2], v[3])):
                        T.append(t)
                        c0.append(lo)
                        c1.append(hi)
    return P, T, c0, c1


def icosphere(r, levels):
    """Points and triangles (outward normals) of a sphere of radius r."""
    t = (1 + 5 ** 0.5) / 2
    V = [(-1, t, 0), (1, t, 0), (-1, -t, 0), (1, -t, 0), (0, -1, t),
         (0, 1, t), (0, -1, -t), (0, 1, -t), (t, 0, -1), (t, 0, 1),
         (-t, 0, -1), (-t, 0, 1)]
    F = [(0, 11, 5), (0, 5, 1), (0, 1, 7), (0, 7, 10), (0, 10, 11),
         (1, 5, 9), (5, 11, 4), (11, 10, 2), (10, 7, 6), (7, 1, 8),
         (3, 9, 4), (3, 4, 2), (3, 2, 6), (3, 6, 8), (3, 8, 9),
         (4, 9, 5), (2, 4, 11), (6, 2, 10), (8, 6, 7), (9, 8, 1)]

    def unit(v):
        n = math.sqrt(sum(c * c for c in v))
        return tuple(c / n for c in v)
    V = [unit(v) for v in V]
    for _ in range(levels):
        mid, G = {}, []

        def m(a, b):
            k = (min(a, b), max(a, b))
            if k not in mid:
                V.append(unit([V[a][i] + V[b][i] for i in range(3)]))
                mid[k] = len(V) - 1
            return mid[k]
        for a, b, c in F:
            d, e, f = m(a, b), m(b, c), m(c, a)
            G += [(a, d, f), (b, e, d), (c, f, e), (d, e, f)]
        F = G
    return [tuple(r * c for c in v) for v in V], F


# ---- distances

def d_seg(p, a, b):
    ab = [b[i] - a[i] for i in range(3)]
    ll = sum(c * c for c in ab)
    t = 0.0
    if ll > 0:
        t = sum((p[i] - a[i]) * ab[i] for i in range(3)) / ll
    t = max(0.0, min(1.0, t))
    return math.dist(p, [a[i] + t * ab[i] for i in range(3)])


def cross(u, v):
    return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2],
            u[0] * v[1] - u[1] * v[0])


def dot(u, v):
    return u[0] * v[0] + u[1] * v[1] + u[2] * v[2]


def sub(u, v):
    return (u[0] - v[0], u[1] - v[1], u[2] - v[2])


def d_tri(p, a, b, c):
    """Point to triangle: straight down if that lands inside, else the
    nearest side."""
    n = cross(sub(b, a), sub(c, a))
    nn = math.sqrt(dot(n, n))
    if nn > 0:
        s = dot(sub(p, a), n) / nn
        q = [p[i] - s * n[i] / nn for i in range(3)]
        if all(dot(cross(sub(v, u), sub(q, u)), n) >= 0
               for u, v in ((a, b), (b, c), (c, a))):
            return abs(s)
    return min(d_seg(p, a, b), d_seg(p, b, c), d_seg(p, c, a))


def boxes(P, cells):
    """Each cell's bounding box, for skipping far cells."""
    return [tuple((min(P[i][k] for i in t), max(P[i][k] for i in t))
                  for k in range(3)) for t in cells]


def nearest(p, P, cells, box, best=math.inf, use=None):
    """The distance from p to the nearest cell (triangle or line), best
    if none is nearer. use(i): whether cell i counts."""
    for i, t in enumerate(cells):
        bx, by, bz = box[i]
        dx = max(bx[0] - p[0], p[0] - bx[1], 0.0)
        dy = max(by[0] - p[1], p[1] - by[1], 0.0)
        dz = max(bz[0] - p[2], p[2] - bz[1], 0.0)
        if dx * dx + dy * dy + dz * dz >= best * best:
            continue
        if use is not None and not use(i):
            continue
        q = [P[k] for k in t]
        d = d_tri(p, *q) if len(q) == 3 else d_seg(p, *q)
        if d < best:
            best = d
    return best


# ---- the local feature size (the rule of COMPUTE.md)

def components(n, pairs):
    """Component number of each of n things joined in pairs."""
    pa = list(range(n))

    def root(i):
        while pa[i] != i:
            pa[i] = pa[pa[i]]
            i = pa[i]
        return i
    for a, b in pairs:
        pa[root(a)] = root(b)
    return [root(i) for i in range(n)]


def grade(P, T, f, g):
    """f lowered so that it grows by at most g per unit of length along
    the triangles' sides."""
    nb = [set() for _ in P]
    for t in T:
        for a in range(3):
            u, v = t[a], t[(a + 1) % 3]
            nb[u].add(v)
            nb[v].add(u)
    f = list(f)
    q = [(x, v) for v, x in enumerate(f) if x < math.inf]
    heapq.heapify(q)
    while q:
        x, v = heapq.heappop(q)
        if x > f[v]:
            continue
        for w in nb[v]:
            y = x + g * math.dist(P[v], P[w])
            if y < f[w]:
                f[w] = y
                heapq.heappush(q, (y, w))
    return f


def mean_edge(P, T):
    s = sum(math.dist(P[t[a]], P[t[(a + 1) % 3]]) for t in T
            for a in range(3))
    return s / (3 * len(T))


def feature_size(P, T, c0, c1, ball):
    """The local feature size at every vertex, and the feature lines.
    ball: at each vertex the radius of its smaller kept medial ball
    (inf: none)."""
    edges = {}
    for i, t in enumerate(T):
        for a in range(3):
            e = (min(t[a], t[(a + 1) % 3]), max(t[a], t[(a + 1) % 3]))
            edges.setdefault(e, []).append(i)
    cs = math.cos(math.radians(SHARP))

    def normal(i):
        """turned to the smaller material, so neighbors agree"""
        a, b, c = (P[k] for k in T[i])
        n = cross(sub(b, a), sub(c, a))
        s = math.sqrt(dot(n, n))
        if c0[i] > c1[i]:
            s = -s
        return [x / s for x in n]
    line, join = [], []
    for e, ts in edges.items():
        smooth = (len(ts) == 2 and
                  {c0[ts[0]], c1[ts[0]]} == {c0[ts[1]], c1[ts[1]]} and
                  dot(normal(ts[0]), normal(ts[1])) >= cs)
        if smooth:
            join.append(ts)
        else:
            line.append(e)
    patch = components(len(T), join)
    # chains: feature edges joined where exactly two of them meet
    at = {}
    for k, e in enumerate(line):
        for v in e:
            at.setdefault(v, []).append(k)
    chain = components(len(line), [ks for ks in at.values()
                                   if len(ks) == 2])
    vp = [set() for _ in P]          # the patches at a vertex
    for i, t in enumerate(T):
        for v in t:
            vp[v].add(patch[i])
    vc = {v: {chain[k] for k in ks} for v, ks in at.items()}
    meet = {}                        # patches that share a vertex
    for s in vp:
        for p in s:
            meet.setdefault(p, set()).update(s)
    cmeet, touch = {}, {}            # chains: the same; their patches
    for v, s in vc.items():
        for c in s:
            cmeet.setdefault(c, set()).update(s)
            touch.setdefault(c, set()).update(vp[v])
    bt, bl = boxes(P, T), boxes(P, line)
    far = REACH * mean_edge(P, T)
    out = []
    for v, p in enumerate(P):
        skip = set().union(*(meet[q] for q in vp[v])) if vp[v] else set()
        d = nearest(p, P, T, bt, far, lambda i: patch[i] not in skip)
        if v in vc:
            sc = set().union(*(cmeet[c] for c in vc[v]))
        else:
            sc = {c for c in touch if touch[c] & vp[v]}
        d = nearest(p, P, line, bl, d, lambda k: chain[k] not in sc)
        out.append(d if d < far else math.inf)
    a = grade(P, T, out, 0.3 / 0.7)
    b = grade(P, T, ball, 0.3 / 0.9)
    return [min(x, y) for x, y in zip(a, b)], line


def volumes(P, T, c0, c1):
    """Each material's volume from the triangles around it."""
    V = {}
    o = P[0]
    for t, a, b in zip(T, c0, c1):
        u, v, w = (sub(P[k], o) for k in t)
        x = dot(u, cross(v, w)) / 6
        V[b] = V.get(b, 0.0) + x
        V[a] = V.get(a, 0.0) - x
    V.pop(0, None)
    return V


# ---- files

def write_points(path, P, imt):
    with open(path, 'w') as f:
        f.write('%d 0 1 0 0\n' % len(P))
        for i, p in enumerate(P):
            f.write('%d %.17g %.17g %.17g\n' % ((i + 1,) + tuple(p)))
        f.write('1 1\nimt1, integer\n')
        for i, m in enumerate(imt):
            f.write('%d %d\n' % (i + 1, m))


def write_surface(path, P, T, c0=None, c1=None):
    lab = c0 is not None
    with open(path, 'w') as f:
        f.write('%d %d 0 %d 0\n' % (len(P), len(T), 2 if lab else 0))
        for i, p in enumerate(P):
            f.write('%d %.17g %.17g %.17g\n' % ((i + 1,) + tuple(p)))
        for i, t in enumerate(T):
            f.write('%d 1 tri %d %d %d\n' % (i + 1, t[0] + 1, t[1] + 1,
                                             t[2] + 1))
        if lab:
            f.write('2 1 1\nitetclr0, integer\nitetclr1, integer\n')
            for i in range(len(T)):
                f.write('%d %d %d\n' % (i + 1, c0[i], c1[i]))


def read_avs(path):
    """points, triangles, vertex attributes, cell attributes."""
    with open(path) as f:
        L = f.read().split('\n')
    nn, nc, na, ca = (int(x) for x in L[0].split()[:4])
    P = [tuple(float(x) for x in L[1 + i].split()[1:4]) for i in range(nn)]
    k = 1 + nn
    T = [tuple(int(x) - 1 for x in L[k + i].split()[3:]) for i in range(nc)]
    k += nc
    res = []
    for m, n in ((na, nn), (ca, nc)):
        A = {}
        if m:
            nf = int(L[k].split()[0])
            names = [L[k + 1 + i].split(',')[0].strip() for i in range(nf)]
            k += 1 + nf
            for i, name in enumerate(names):
                A[name] = [float(L[k + j].split()[1 + i])
                           for j in range(n)]
            k += n
        res.append(A)
    return P, T, res[0], res[1]


def read_vtu(path):
    """An ascii .vtu file: {array name: numbers}."""
    out, cur = {}, None
    with open(path) as f:
        for ln in f:
            if '<DataArray' in ln:
                cur = out.setdefault(ln.split('Name="')[1].split('"')[0],
                                     [])
                num = float if 'Float' in ln else int
            elif '</DataArray' in ln:
                cur = None
            elif cur is not None:
                cur += [num(x) for x in ln.split()]
    return out
