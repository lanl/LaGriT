"""cvorlib.py: models for test_conforming_voronoi, and what is measured on
the meshes. Standard library only.

2D models are outlines: line cells with the material on their right
(itetclr0, from the first vertex to the second) and on their left
(itetclr1). 3D models are triangles with the material on the side their
normal points to (itetclr0) and on the other (itetclr1). 0 is outside.
"""
import math

# ---------------------------------------------------------------- 2D


def rows(points):
    """The segments around a polygon, from vertex to vertex."""
    n = len(points)
    return [(i, (i + 1) % n) for i in range(n)]


def circle(x, y, r, n):
    """n points on a circle, counterclockwise."""
    return [(x + r * math.cos(2 * math.pi * i / n),
             y + r * math.sin(2 * math.pi * i / n)) for i in range(n)]


def layers2(w, h, lines):
    """A box w wide and h high; material 1 at the bottom, a new one above
    each of the lines (left height, right height), from the bottom up."""
    left = [0.0] + [a for a, _ in lines] + [h]
    right = [0.0] + [b for _, b in lines] + [h]
    n = len(left)
    P = [(0.0, z) for z in left] + [(w, z) for z in right]
    S = [(0, n, 0, 1), (n - 1, 2 * n - 1, n - 1, 0)]
    for k in range(n - 1):
        S.append((k, k + 1, k + 1, 0))              # up the left side
        S.append((n + k, n + k + 1, 0, k + 1))      # up the right side
        if k:
            S.append((k, n + k, k, k + 1))          # an interface
    return P, S


def box_with_circle(w, h, x, y, r, n, inside):
    """A box of material 1 with a circle of n sides; inside: the material
    in it (0: a hole)."""
    P = [(0.0, 0.0), (w, 0.0), (w, h), (0.0, h)]
    S = [(a, b, 0, 1) for a, b in rows(P)]
    S += [(a + 4, b + 4, 1, inside) for a, b in rows(range(n))]
    return P + circle(x, y, r, n), S


# ---------------------------------------------------------------- 3D

def block(lo, hi, inside, outside, P, T):
    """A box: 12 triangles, added to P and T."""
    k = len(P)
    P += [(x, y, z) for z in (lo[2], hi[2]) for y in (lo[1], hi[1])
          for x in (lo[0], hi[0])]
    for a, b, c, d in ((0, 2, 3, 1), (4, 5, 7, 6), (0, 1, 5, 4),
                       (2, 6, 7, 3), (0, 4, 6, 2), (1, 3, 7, 5)):
        # the normals point out of the box
        T += [(k + a, k + b, k + c, outside, inside),
              (k + a, k + c, k + d, outside, inside)]


def ball(center, r, level, inside, outside, P, T):
    """A sphere: an icosahedron, each triangle cut in 4, level times."""
    g = (1 + math.sqrt(5)) / 2
    V = [(-1, g, 0), (1, g, 0), (-1, -g, 0), (1, -g, 0), (0, -1, g),
         (0, 1, g), (0, -1, -g), (0, 1, -g), (g, 0, -1), (g, 0, 1),
         (-g, 0, -1), (-g, 0, 1)]
    F = [(0, 11, 5), (0, 5, 1), (0, 1, 7), (0, 7, 10), (0, 10, 11),
         (1, 5, 9), (5, 11, 4), (11, 10, 2), (10, 7, 6), (7, 1, 8),
         (3, 9, 4), (3, 4, 2), (3, 2, 6), (3, 6, 8), (3, 8, 9), (4, 9, 5),
         (2, 4, 11), (6, 2, 10), (8, 6, 7), (9, 8, 1)]

    def unit(p):
        """p, 1 from the center"""
        s = math.sqrt(sum(c * c for c in p))
        return tuple(c / s for c in p)
    V = [unit(p) for p in V]
    for _ in range(level):
        mid, G = {}, []

        def half(a, b):
            """the vertex in the middle of edge a-b"""
            k = (min(a, b), max(a, b))
            if k not in mid:
                V.append(unit([p + q for p, q in zip(V[a], V[b])]))
                mid[k] = len(V) - 1
            return mid[k]
        for a, b, c in F:
            x, y, z = half(a, b), half(b, c), half(c, a)
            G += [(a, x, z), (b, y, x), (c, z, y), (x, y, z)]
        F = G
    k = len(P)
    P += [tuple(c + r * q for c, q in zip(center, p)) for p in V]
    T += [(a + k, b + k, c + k, outside, inside) for a, b, c in F]


def ring(r0, r1, height, n, nr, nz):
    """A disk of rock, from r0 to r1, with a well through it: n sides."""
    P, T, at = [], [], {}

    def v(i, k, z):
        """the vertex at angle i, on circle k, at level z"""
        key = (i % n, k, z)
        if key not in at:
            r = r0 * (r1 / r0) ** (k / nr)
            a = 2 * math.pi * (i % n) / n
            P.append((r * math.cos(a), r * math.sin(a), height * z / nz))
            at[key] = len(P) - 1
        return at[key]
    for i in range(n):
        for k in range(nr):
            for z, up in ((0, False), (nz, True)):
                a, b, c, d = (v(i, k, z), v(i, k + 1, z), v(i + 1, k + 1, z),
                              v(i + 1, k, z))
                q = ((a, b, c), (a, c, d)) if up else ((a, c, b), (a, d, c))
                T += [t + (0, 1) for t in q]
        for z in range(nz):
            for k, out in ((nr, True), (0, False)):
                a, b, c, d = (v(i, k, z), v(i + 1, k, z), v(i + 1, k, z + 1),
                              v(i, k, z + 1))
                q = ((a, b, c), (a, c, d)) if out else ((a, c, b), (a, d, c))
                T += [t + (0, 1) for t in q]
    return P, T


def slabs(w, d, h, heights, n=1):
    """A box with interfaces: from the bottom up, each (z at x = 0, z at
    x = w). The materials are 1, 2, ... Every wall is cut into the
    layers' four-sided pieces."""
    P, T, at = [], [], {}
    z = [(0.0, 0.0)] + list(heights) + [(h, h)]
    xs = [w * i / n for i in range(n + 1)]

    def v(i, j, k):
        """the vertex at grid line i in x, j in y, on surface k"""
        if (i, j, k) not in at:
            a, b = z[k]
            P.append((xs[i], d * j, a + (b - a) * xs[i] / w))
            at[i, j, k] = len(P) - 1
        return at[i, j, k]

    def quad(a, b, c, e, m0, m1):
        """two triangles; the normal points to m0"""
        T.append((a, b, c, m0, m1))
        T.append((a, c, e, m0, m1))
    for k in range(len(z)):
        above = k + 1 if k < len(z) - 1 else 0
        for i in range(n):
            quad(v(i, 0, k), v(i + 1, 0, k), v(i + 1, 1, k), v(i, 1, k),
                 above, k)
        if not above:
            continue
        for i in range(n):
            quad(v(i, 0, k), v(i + 1, 0, k), v(i + 1, 0, k + 1),
                 v(i, 0, k + 1), 0, k + 1)
            quad(v(i, 1, k), v(i, 1, k + 1), v(i + 1, 1, k + 1),
                 v(i + 1, 1, k), 0, k + 1)
        quad(v(0, 0, k), v(0, 0, k + 1), v(0, 1, k + 1), v(0, 1, k), 0,
             k + 1)
        quad(v(n, 0, k), v(n, 1, k), v(n, 1, k + 1), v(n, 0, k + 1), 0,
             k + 1)
    return P, T


# --------------------------------------------------------------- files

def write_avs(path, P, C, shift=(0.0, 0.0, 0.0)):
    """Lines (a, b, itetclr0, itetclr1) or triangles (a, b, c, ...); or
    points only."""
    kind = 'line' if C and len(C[0]) == 4 else 'tri'
    with open(path, 'w') as f:
        f.write('%d %d 0 %d 0\n' % (len(P), len(C), 2 if C else 0))
        for i, p in enumerate(P):
            q = [c + s for c, s in zip(tuple(p) + (0.0,), shift)]
            f.write('%d %.17g %.17g %.17g\n' % (i + 1, *q))
        for i, c in enumerate(C):
            f.write('%d 1 %s %s\n' % (i + 1, kind, ' '.join(
                str(v + 1) for v in c[:-2])))
        if not C:
            return
        f.write('2 1 1\nitetclr0, integer\nitetclr1, integer\n')
        for i, c in enumerate(C):
            f.write('%d %d %d\n' % (i + 1, c[-2], c[-1]))


def read_seeds(path):
    """The vertices of an AVS file, and their imt1."""
    with open(path) as f:
        n, m, k = (int(w) for w in f.readline().split()[:3])
        X = [tuple(float(w) for w in f.readline().split()[1:4])
             for _ in range(n)]
        for _ in range(m + 1):
            f.readline()
        names = [f.readline().split(',')[0].strip() for _ in range(k)]
        c = names.index('imt1') + 1
        return X, [int(float(f.readline().split()[c])) for _ in range(n)]


def read_stor(path):
    """A .stor file. Out: the volumes, {(i, j): area / distance}, i < j"""
    with open(path) as f:
        L = f.read().split('\n')
    nval, neq, n3, nac = (int(w) for w in L[2].split()[:4])
    t = ' '.join(L[3:]).split()
    nc = n3 - neq - 1
    vol = [float(w) for w in t[:neq]]
    row = [int(w) - neq - 1 for w in t[neq:2 * neq + 1]]
    p = 2 * neq + 1
    col = [int(w) - 1 for w in t[p:p + nc]]
    ptr = [int(w) - 1 for w in t[p + nc:p + 2 * nc]]
    p += 2 * nc + 2 * neq + 1
    val = [float(w) for w in t[p:p + nval]]
    a = {}
    for i in range(neq):
        for q in range(row[i], row[i + 1]):
            if col[q] > i:
                a[i, col[q]] = -val[ptr[q]]
    return vol, a


# ------------------------------------------------------- what is measured

def cell2(X, near, i, big):
    """The Voronoi cell of point i in the plane: a polygon. near(i, r): the
    points within r of it."""
    r = big / 64.0
    while True:
        P = [(-big, -big), (big, -big), (big, big), (-big, big)]
        for j in near(i, r):
            ax, ay = X[j][0] - X[i][0], X[j][1] - X[i][1]
            P = clip(P, ax, ay, (ax * ax + ay * ay) / 2)
        far = max(math.hypot(*p) for p in P)
        if r >= 2 * far or r > 4 * big:
            return [(X[i][0] + x, X[i][1] + y) for x, y in P]
        r = min(2 * r, 2 * far * 1.0001)


def section(X, m, y, ghost, width):
    """The cut at y through the Voronoi cells of points in space:
    (material, polygon in x and z) for each cell it meets. width: no cell
    is wider than this."""
    N = [i for i, p in enumerate(X) if abs(p[1] - y) < width]
    Q = [(X[i][0], X[i][2]) for i in N]
    near = neighbors(Q, width / 16)
    for k, i in enumerate(N):
        dy = X[i][1] - y
        if m[i] == ghost or abs(dy) > width / 2:
            continue
        r = max(width / 32, 1.5 * abs(dy))
        while True:
            P = [(-width, -width), (width, -width), (width, width),
                 (-width, width)]
            for n in near(k, r):
                ax, az = Q[n][0] - Q[k][0], Q[n][1] - Q[k][1]
                b = (ax * ax + az * az + (X[N[n]][1] - y) ** 2 - dy * dy) / 2
                P = clip(P, ax, az, b)
                if not P:
                    break
            # a point farther than this cannot cut what is left
            far = max((math.hypot(*p) for p in P), default=0.0)
            if not P or r >= far + math.hypot(far, dy) or r > 2 * width:
                break
            r *= 1.6
        if len(P) > 2:
            yield m[i], [(Q[k][0] + u, Q[k][1] + v) for u, v in P]


def clip(P, ax, ay, b):
    """The part of polygon P where ax x + ay y <= b."""
    Q = []
    for k, p in enumerate(P):
        q = P[(k + 1) % len(P)]
        dp, dq = ax * p[0] + ay * p[1] - b, ax * q[0] + ay * q[1] - b
        if dp <= 0:
            Q.append(p)
        if dp * dq < 0:
            s = dp / (dp - dq)
            Q.append((p[0] + s * (q[0] - p[0]), p[1] + s * (q[1] - p[1])))
    return Q


def content(P, C):
    """The area (2D) or volume (3D) of each material of a model."""
    v = {}
    for c in C:
        p = [P[k] for k in c[:-2]]
        if len(p) == 2:
            # the left side is inside when going round counterclockwise
            q = (p[0][0] * p[1][1] - p[1][0] * p[0][1]) / 2
        else:
            a, b, d = p
            q = (a[0] * (b[1] * d[2] - b[2] * d[1]) +
                 a[1] * (b[2] * d[0] - b[0] * d[2]) +
                 a[2] * (b[0] * d[1] - b[1] * d[0])) / 6
        v[c[-1]] = v.get(c[-1], 0.0) + q
        v[c[-2]] = v.get(c[-2], 0.0) - q
    return {u: q for u, q in v.items() if u}


def neighbors(X, h):
    """A function near(i, r) for cell2, by a grid of squares h wide."""
    G = {}
    for i, p in enumerate(X):
        G.setdefault((int(p[0] // h), int(p[1] // h)), []).append(i)
    x = [k[0] for k in G]
    y = [k[1] for k in G]
    lim = min(x), max(x), min(y), max(y)

    def near(i, r):
        """the points within r of point i, the nearest first"""
        a, b = X[i][0], X[i][1]
        out = []
        for u in range(max(lim[0], int((a - r) // h)),
                       min(lim[1], int((a + r) // h)) + 1):
            for v in range(max(lim[2], int((b - r) // h)),
                           min(lim[3], int((b + r) // h)) + 1):
                for j in G.get((u, v), ()):
                    d = (X[j][0] - a) ** 2 + (X[j][1] - b) ** 2
                    if j != i and d <= r * r:
                        out.append((d, j))
        return [j for _, j in sorted(out)]
    return near


def area(P):
    """The area of a polygon."""
    x, y = P[0][0], P[0][1]             # large coordinates lose digits
    return abs(sum((P[k - 1][0] - x) * (p[1] - y) -
                   (p[0] - x) * (P[k - 1][1] - y)
                   for k, p in enumerate(P))) / 2


def flow(X, m, a, fixed, K, exact):
    """Steady flow on the control volumes: the head of every vertex but the
    fixed ones, whose heads are given by the exact answer.

    a: area / distance of each connection, from the .stor file. The face
    between two vertices is halfway between them, so the conductivity
    there is the harmonic mean of the two materials'. K: {material:
    conductivity}; a vertex of material 0 (a ghost) has its neighbor's.
    exact(p): the head at p.
    Out: the largest and the mean error, over the range of the heads."""
    H = [exact(p) for p in X]
    real = [i for i in range(len(X)) if i not in fixed]
    num = {i: k for k, i in enumerate(real)}
    n = len(real)
    rows_, diag, b = [[] for _ in real], [0.0] * n, [0.0] * n
    for (i, j), c in a.items():
        if c <= 0 or (i in fixed and j in fixed):
            continue
        ki, kj = K[m[i] or m[j]], K[m[j] or m[i]]
        c *= 2 * ki * kj / (ki + kj)
        for p, q in ((i, j), (j, i)):
            if p in num:
                diag[num[p]] += c
                if q in num:
                    rows_[num[p]].append((num[q], c))
                else:
                    b[num[p]] += c * H[q]
    # conjugate gradients, scaled by the diagonal
    x = [0.0] * n
    r = b[:]
    z = [u / d for u, d in zip(r, diag)]
    p = z[:]
    rz = sum(u * v for u, v in zip(r, z))
    first = rz
    for _ in range(20 * n):
        if rz <= 1e-28 * first:
            break
        q = [d * u - sum(c * p[j] for j, c in row)
             for d, u, row in zip(diag, p, rows_)]
        s = rz / sum(u * v for u, v in zip(p, q))
        x = [u + s * v for u, v in zip(x, p)]
        r = [u - s * v for u, v in zip(r, q)]
        z = [u / d for u, d in zip(r, diag)]
        old, rz = rz, sum(u * v for u, v in zip(r, z))
        p = [u + rz / old * v for u, v in zip(z, p)]
    H = [H[i] for i in real]
    span = max(H) - min(H)
    e = [abs(u - v) / span for u, v in zip(x, H)]
    return max(e), sum(e) / n
