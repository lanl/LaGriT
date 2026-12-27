"""refinelib.py: test_refine's meshes, the rules of refine, mesh checks.

Python 3 standard library only. The rules are written from
docs/pages/docs/commands/REFINE.md, not from the Fortran, so that a
difference means that the code and the manual do not agree.

A mesh is (P, T, C): vertices, cells (tuples of vertex numbers from 0),
and the material of each cell. Cell kinds: tet, tri, quad, hex.
"""
import math

EDGES = {'tri': [(1, 2), (2, 0), (0, 1)],
         'tet': [(0, 1), (0, 2), (0, 3), (1, 2), (1, 3), (2, 3)],
         'quad': [(0, 1), (1, 2), (2, 3), (3, 0)],
         'hex': [(0, 1), (1, 2), (2, 3), (3, 0), (4, 5), (5, 6), (6, 7),
                 (7, 4), (0, 4), (1, 5), (2, 6), (3, 7)]}
FACES = {'tet': [(1, 2, 3), (0, 3, 2), (0, 1, 3), (0, 2, 1)],
         'tri': [(0, 1, 2)], 'quad': [(0, 1, 2, 3)],
         'hex': [(0, 3, 2, 1), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5),
                 (2, 3, 7, 6), (3, 0, 4, 7)]}


def sub(a, b):
    return (a[0] - b[0], a[1] - b[1], a[2] - b[2])


def cross(u, v):
    return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2],
            u[0] * v[1] - u[1] * v[0])


def dot(u, v):
    return u[0] * v[0] + u[1] * v[1] + u[2] * v[2]


def norm(u):
    return math.sqrt(dot(u, u))


def mean(pts):
    return tuple(sum(p[k] for p in pts) / len(pts) for k in range(3))


def area(p):
    """Area of a flat polygon."""
    s = [0.0, 0.0, 0.0]
    for a, b in zip(p[1:], p[2:]):
        c = cross(sub(a, p[0]), sub(b, p[0]))
        s = [x + y for x, y in zip(s, c)]
    return norm(s) / 2


def size(kind, p):
    """Signed volume of a cell (tet, hex) or signed area (tri, quad, in
    the xy plane)."""
    def tv(a, b, c, d):
        return dot(sub(b, a), cross(sub(c, a), sub(d, a))) / 6
    if kind == 'tet':
        return tv(*p)
    if kind == 'hex':
        # 6 tets around the diagonal 0-6; LaGriT's hexes in these tests
        # are blocks with straight sides
        r = ((1, 2), (2, 3), (3, 7), (7, 4), (4, 5), (5, 1))
        return sum(tv(p[0], p[a], p[b], p[6]) for a, b in r)
    s = 0.0
    for a, b in zip(p[1:], p[2:]):
        s += cross(sub(a, p[0]), sub(b, p[0]))[2] / 2
    return s


# ---- the input meshes: one block model, uneven steps, two materials

X = (0.0, 1.0, 2.2)
Y = (0.0, 0.9, 2.0)
Z = (0.0, 1.1, 2.0)


def mesh(kind, xs=X, ys=Y, zs=Z, scale=1.0):
    """hex and quad: the blocks; tet: 6 per block; tri: 2 per block.
    Material 1 where x < xs[1], else 2."""
    nx, ny = len(xs), len(ys)
    nz = len(zs) if kind in ('tet', 'hex') else 1
    P = [(scale * x, scale * y, scale * z) for z in zs[:nz] for y in ys
         for x in xs]
    v = lambda i, j, k: i + nx * (j + ny * k)  # noqa: E731
    T, C = [], []
    for k in range(max(nz - 1, 1)):
        for j in range(ny - 1):
            for i in range(nx - 1):
                q = [v(i, j, k), v(i + 1, j, k), v(i + 1, j + 1, k),
                     v(i, j + 1, k)]
                if nz > 1:
                    q += [n + nx * ny for n in q]
                if kind in ('hex', 'quad'):
                    new = [tuple(q)]
                elif kind == 'tri':
                    new = [(q[0], q[1], q[2]), (q[0], q[2], q[3])]
                else:
                    r = ((1, 2), (2, 3), (3, 7), (7, 4), (4, 5), (5, 1))
                    new = [(q[0], q[a], q[b], q[6]) for a, b in r]
                # LaGriT counts cells listed this way round as positive
                if kind == 'tet':
                    new = [(a, b, d, c) for a, b, c, d in new]
                if kind == 'hex':
                    new = [q[4:] + q[:4] for q in new]
                T += new
                C += [1 if i == 0 else 2] * len(new)
    return P, T, C


def write_avs(path, kind, P, T, C, F):
    """F: {name: vertex values}, all real."""
    with open(path, 'w') as f:
        f.write('%d %d %d 0 0\n' % (len(P), len(T), len(F)))
        for i, p in enumerate(P):
            f.write('%d %.17g %.17g %.17g\n' % ((i + 1,) + p))
        for i, t in enumerate(T):
            f.write('%d %d %s %s\n' % (i + 1, C[i], kind, ' '.join(
                str(n + 1) for n in t)))
        f.write('%d%s\n' % (len(F), ' 1' * len(F)))
        for n in F:
            f.write('%s, real\n' % n)
        for i in range(len(P)):
            f.write('%d %s\n' % (i + 1, ' '.join('%.17g' % F[n][i]
                                                 for n in F)))


def read_avs(path):
    """P, T, C, {vertex attribute: values}, {cell attribute: values}"""
    L = open(path).read().split('\n')
    nn, nc, na, ca = (int(x) for x in L[0].split()[:4])
    P = [tuple(float(x) for x in s.split()[1:4]) for s in L[1:1 + nn]]
    W = [s.split() for s in L[1 + nn:1 + nn + nc]]
    T = [tuple(int(x) - 1 for x in w[3:]) for w in W]
    C = [int(w[1]) for w in W]
    k, out = 1 + nn + nc, []
    for m, n in ((na, nn), (ca, nc)):
        A = {}
        if m:
            nf = int(L[k].split()[0])
            names = [L[k + 1 + i].split(',')[0].strip() for i in range(nf)]
            k += 1 + nf
            for i, name in enumerate(names):
                A[name] = [float(L[k + j].split()[1 + i]) for j in range(n)]
            k += n
        out.append(A)
    return P, T, C, out[0], out[1]


# ---- the criteria: does an object (its vertices p, field values f) count?

def pairs(kind, obj):
    """The pairs of positions in obj (an edge, a face or a cell) that are
    its edges."""
    if len(obj) == 2:
        return [(0, 1)]
    if kind == 'tet' and len(obj) == 4:
        return EDGES['tet']
    if kind == 'hex' and len(obj) == 8:
        return EDGES['hex']
    n = len(obj)
    return [(i, (i + 1) % n) for i in range(n)]


def obj_size(kind, p):
    """Length of an edge, area of a face, tri or quad, volume of a cell."""
    if len(p) == 2:
        return math.dist(*p)
    if kind in ('tri', 'quad') or len(p) == 3 or (kind == 'hex' and
                                                  len(p) == 4):
        return area(p)
    return abs(size(kind, p))


def longest(kind, p):
    """The longest edge of a face or cell."""
    return max(math.dist(p[a], p[b]) for a, b in pairs(kind, p))


def grad(p, f):
    """Size of the gradient of a linear field on a tet, or on a triangle in
    its own plane, from the values f at the vertices p."""
    e = [sub(q, p[0]) for q in p[1:]]
    if len(e) == 2:
        e.append(cross(e[0], e[1]))
        f = list(f) + [f[0]]
    det = dot(e[0], cross(e[1], e[2]))
    g = [0.0] * 3
    for i in range(3):
        c = cross(e[(i + 1) % 3], e[(i + 2) % 3])
        g = [a + b * (f[i + 1] - f[0]) / det for a, b in zip(g, c)]
    return norm(g)


def radius(p):
    """Radius of the circle or sphere through the vertices of a triangle
    or a tet."""
    if len(p) == 3:
        a, b, c = (math.dist(p[i], p[j]) for i, j in ((0, 1), (1, 2), (2, 0)))
        return a * b * c / (4 * area(p))
    # from the volume and the products of the three pairs of opposite edges
    V = abs(size('tet', p))
    q = [math.dist(p[a], p[b]) * math.dist(p[c], p[d]) for a, b, c, d in
         ((0, 1, 2, 3), (0, 2, 1, 3), (0, 3, 1, 2))]
    h = sum(q) / 2
    return math.sqrt(h * (h - q[0]) * (h - q[1]) * (h - q[2])) / (6 * V)


def aspect(p):
    """1 for an equilateral triangle or tet, 0 for a flat one: twice (3
    times) the inscribed over the circumscribed radius."""
    if len(p) == 3:
        return 2 * (2 * area(p) / sum(math.dist(p[i], p[j]) for i, j in (
            (0, 1), (1, 2), (2, 0)))) / radius(p)
    s = sum(area([p[i] for i in f]) for f in FACES['tet'])
    return 3 * (3 * abs(size('tet', p)) / s) / radius(p)


def lam(p, f):
    """lambda: the mean of the field over its gradient and the radius of
    the circle or sphere through the vertices; for an edge, over the
    difference. Infinite for a constant field."""
    m = abs(sum(f) / len(f))
    if max(f) == min(f):
        return math.inf
    if len(p) == 2:
        return m / abs(f[0] - f[1])
    return m / (grad(p, f) * radius(p))


def value(rule, typ, kind, p, f):
    """The number that is compared with xvalue, and True if the object
    counts when it is larger, False when it is smaller."""
    if rule == 'constant':
        return max(f), True
    if rule == 'delta':
        return max(abs(f[a] - f[b]) for a, b in pairs(kind, p)), True
    if rule == 'maxsize':
        if typ in ('faceedge', 'tetedge'):
            return longest(kind, p), True
        return obj_size(kind, p), True
    if rule == 'aspect':
        return aspect(p), False
    if rule == 'lambda':
        return lam(p, f), False
    raise ValueError(rule)


def counts(rule, x, typ, kind, p, f):
    """REFINE.md, Refine Methods: is this object refined?"""
    if rule == 'junction':
        return min(f) < x < max(f)
    v, larger = value(rule, typ, kind, p, f)
    return v > x if larger else v < x


def objects(kind, t, typ, rule):
    """The objects of cell t that refine type typ tests. The faces of a
    triangle are its edges, but maxsize / face tests its area."""
    if typ in ('element', 'tetedge') or (
            kind == 'tri' and typ == 'face' and rule == 'maxsize'):
        return [t]
    if typ == 'edge' or kind == 'tri':
        return [(t[a], t[b]) for a, b in EDGES[kind]]
    return [tuple(t[i] for i in f) for f in FACES[kind]]


def expected(kind, M, F, rule, x, typ, S=None, inclusive=False):
    """The new vertices the manual asks for, as {ids: place}: the old
    vertices whose mean the new one is. S: the point set (None: all). An
    object counts if it meets the criterion and all of its vertices
    (inclusive: at least one) are in S.

    element: tet the center, tri all edges, quad and hex all edges, the
    face centers and the center; face: the center (tri: the edges); edge:
    the middle; faceedge, tetedge: all edges of the face or cell."""
    P, T, C = M
    out = {}

    def add(o):
        out[tuple(sorted(o))] = mean([P[v] for v in o])
    for t in T:
        for o in objects(kind, t, typ, rule):
            n = len(o) if S is None else sum(v in S for v in o)
            if n < (1 if inclusive else len(o)) or not counts(
                    rule, x, typ, kind, [P[v] for v in o],
                    [F[v] for v in o]):
                continue
            if kind in ('quad', 'hex'):
                add(o)
                if kind == 'hex':
                    for f in FACES['hex']:
                        add(tuple(t[i] for i in f))
            if len(o) == 2 or (kind == 'tet' and typ in ('element', 'face')):
                add(o)
            else:
                for a, b in pairs(kind, o):
                    add((o[a], o[b]))
    return out


def threshold(kind, rule, typ, M, F):
    """An xvalue in the middle of the values that the objects of this mesh
    take, so that some count and some do not."""
    P, T, _ = M
    v = set()
    for t in T:
        for o in objects(kind, t, typ, rule):
            p, f = [P[i] for i in o], [F[i] for i in o]
            v.add(round(value('constant' if rule == 'junction' else rule,
                              typ, kind, p, f)[0], 9))
    v = sorted(v - {math.inf})
    if len(v) < 2:
        return v[0] * 0.9
    k = len(v) // 2
    return (v[k - 1] + v[k]) / 2


# ---- is the refined mesh sound?

def sound(kind, M0, M1, tol=1e-9):
    """What is wrong with the refined mesh M1 of M0 (a list of words)."""
    bad = []
    P0, T0, C0 = M0
    P1, T1, C1 = M1
    v0 = [size(kind, [P0[i] for i in t]) for t in T0]
    v1 = [size(kind, [P1[i] for i in t]) for t in T1]
    sg = 1 if sum(v0) > 0 else -1
    tot = abs(sum(v0))
    if abs(sum(v1) - sum(v0)) > tol * tot:
        bad.append('size %.6g -> %.6g' % (sum(v0), sum(v1)))
    n = sum(sg * v <= tol * tot / len(v0) for v in v1)
    if n:
        bad.append('%d cells flat or inverted' % n)
    for m in sorted(set(C0) | set(C1)):
        a = sum(v for v, c in zip(v0, C0) if c == m)
        b = sum(v for v, c in zip(v1, C1) if c == m)
        if abs(a - b) > tol * tot:
            bad.append('material %d: %.4g -> %.4g' % (m, a, b))
    # vertices at one place count as one (interfaces can have two)
    at, idx = {}, []
    s = max(max(abs(c) for c in p) for p in P0) or 1.0
    for p in P1:
        idx.append(at.setdefault(tuple(round(c / s, 9) for c in p), len(at)))
    use = {}
    for t in T1:
        for i in t:
            use.setdefault(idx[i], set()).add(i)
    n = sum(len(u) > 1 for u in use.values())
    if n and tol < 1:
        bad.append('%d places with 2 or more vertices in use' % n)
    d3 = kind in ('tet', 'hex')
    side = {}
    for t in T1:
        for f in (FACES[kind] if d3 else EDGES[kind]):
            k = tuple(sorted(idx[t[i]] for i in f))
            side.setdefault(k, []).append([P1[t[i]] for i in f])

    def rim(sd):
        return sum(obj_size(kind, p[0]) for p in sd.values() if len(p) == 1)
    old = {}
    for t in T0:
        for f in (FACES[kind] if d3 else EDGES[kind]):
            old.setdefault(tuple(sorted(t[i] for i in f)), []).append(
                [P0[t[i]] for i in f])
    if any(len(p) > 2 for p in side.values()):
        bad.append('a side on 3 or more cells')
    a, b = rim(old), rim(side)
    if abs(a - b) > 1e-7 * a:
        bad.append('cells do not match: outer boundary %.5g -> %.5g' % (a, b))
    return bad
