"""condlib.py: layered models for test_condition (tets, and triangles in
2D), and what is measured on a mesh. Standard library only.

A model is a grid of columns. Each surface between two units is a function
z(x, y); each unit is the space between two surfaces. Every quad of the
grid is two triangles, every prism three tets. Where a unit has no
thickness its two vertices are one, and the tets that collapse are left
out: a unit that pinches out ends in an edge.
"""
import math

# face k of a tet, opposite of vertex k
FACES = ((1, 2, 3), (0, 3, 2), (0, 1, 3), (0, 2, 1))


def sub(a, b):
    """a - b"""
    return (a[0] - b[0], a[1] - b[1], a[2] - b[2])


def cross(a, b):
    """a x b"""
    return (a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2],
            a[0] * b[1] - a[1] * b[0])


def dot(a, b):
    """a . b"""
    return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]


def volume(X, t):
    """The volume of tet t, over 0 in LaGriT's order of its vertices."""
    a, b, c, d = (X[v] for v in t)
    return dot(cross(sub(b, a), sub(c, a)), sub(d, a)) / 6.0


def area(X, f):
    """The area of triangle f."""
    n = cross(sub(X[f[1]], X[f[0]]), sub(X[f[2]], X[f[0]]))
    return math.sqrt(dot(n, n)) / 2.0


def layers(xs, ys, surfaces, units, move=None):
    """The tets of the units between the surfaces, from the bottom up.
    xs, ys: the grid lines. A unit is a number, or a function of the middle
    of a quad, so that it can change along the layer. move: a function that
    puts a point somewhere else (to tilt or shift the whole model);
    volumes must not change.
    Out: X, tets, the unit of each tet"""
    X, at = [], {}
    for i, x in enumerate(xs):
        for j, y in enumerate(ys):
            old = None
            for k, z in enumerate(surfaces):
                p = (float(x), float(y), float(z(x, y)))
                if old is None or p[2] - old[2] > 1e-12:
                    X.append(p)
                    old = p
                at[i, j, k] = len(X) - 1
    T, U = [], []
    for i in range(len(xs) - 1):
        for j in range(len(ys) - 1):
            q = ((i, j), (i + 1, j), (i + 1, j + 1), (i, j + 1))
            for tri in ((q[0], q[1], q[2]), (q[0], q[2], q[3])):
                # the corners in the order of the grid, the same from both
                # sides of a shared face: so the three tets of
                # neighboring prisms fit
                a, b, c = sorted(tri)
                for k, u in enumerate(units):
                    if callable(u):
                        u = u((xs[i] + xs[i + 1]) / 2.0,
                              (ys[j] + ys[j + 1]) / 2.0)
                    lo = [at[v + (k,)] for v in (a, b, c)]
                    hi = [at[v + (k + 1,)] for v in (a, b, c)]
                    for t in ((lo[0], lo[1], lo[2], hi[2]),
                              (lo[0], lo[1], hi[1], hi[2]),
                              (lo[0], hi[0], hi[1], hi[2])):
                        if len(set(t)) < 4:
                            continue
                        if volume(X, t) < 0:
                            t = (t[0], t[2], t[1], t[3])
                        T.append(t)
                        U.append(u)
    if move:
        X = [move(p) for p in X]
    return X, T, U


def layers24(xs, ys, surfaces, units):
    """As layers, but every cell is a hex, cut into 24 tets as hextotet / 24
    does: a vertex in its middle and one in the middle of each face. No
    unit may have no thickness."""
    X, T, U, at = [], [], [], {}

    def mid(q):
        """the vertex in the middle of the vertices q, the same for the two
        cells that share a face"""
        q = tuple(sorted(q))
        if q not in at:
            at[q] = len(X)
            X.append(tuple(sum(X[v][i] for v in q) / len(q)
                           for i in range(3)))
        return at[q]

    for i, x in enumerate(xs):
        for j, y in enumerate(ys):
            for k, z in enumerate(surfaces):
                at[i, j, k, 'grid'] = len(X)
                X.append((float(x), float(y), float(z(x, y))))
    for i in range(len(xs) - 1):
        for j in range(len(ys) - 1):
            for k, u in enumerate(units):
                if callable(u):
                    u = u((xs[i] + xs[i + 1]) / 2.0,
                          (ys[j] + ys[j + 1]) / 2.0)
                lo, hi = ([at[p + (l, 'grid')] for p in (
                    (i, j), (i + 1, j), (i + 1, j + 1), (i, j + 1))]
                    for l in (k, k + 1))
                c = mid(lo + hi)
                for q in [lo, hi] + [
                        [lo[a - 1], lo[a], hi[a], hi[a - 1]]
                        for a in range(4)]:
                    f = mid(q)
                    for a in range(4):
                        t = (q[a - 1], q[a], f, c)
                        if volume(X, t) < 0:
                            t = (t[1], t[0], f, c)
                        T.append(t)
                        U.append(u)
    return X, T, U


def on_line(X, T, U, tets, x, y):
    """What a vertical line at x, y goes through, from the bottom up:
    [[unit, from z, to z], ...]; pieces of one unit on each other are one.
    tets: the numbers of the tets to look at"""
    parts = []
    for i in tets:
        lo, hi = -1e30, 1e30
        for f in FACES[:4]:
            # on the inner side of each face, by the sign of a volume that
            # is linear in z
            a, b, c = (X[T[i][v]] for v in f)
            n = cross(sub(b, a), sub(c, a))
            d = [v for v in T[i] if v not in [T[i][w] for w in f]][0]
            s = 1.0 if dot(n, sub(X[d], a)) > 0 else -1.0
            at0 = s * (n[0] * (x - a[0]) + n[1] * (y - a[1]) - n[2] * a[2])
            if abs(n[2]) < 1e-14:
                if at0 < 0:
                    lo, hi = 1.0, 0.0
            elif s * n[2] > 0:
                lo = max(lo, -at0 / (s * n[2]))
            else:
                hi = min(hi, -at0 / (s * n[2]))
        if hi - lo > 1e-9:
            parts.append([lo, hi, U[i]])
    out = []
    for lo, hi, u in sorted(parts):
        if out and out[-1][0] == u and lo - out[-1][2] < 1e-7:
            out[-1][2] = max(hi, out[-1][2])
        else:
            out.append([u, lo, hi])
    return out


def layers2(xs, surfaces, units, move=None, middle=False):
    """A section: triangles, z(x, 0) of the surfaces as their y, all at the
    same z. Otherwise as layers. All go counterclockwise. middle: every
    cell is cut into four triangles, with a vertex in its middle"""
    X, at = [], {}
    for i, x in enumerate(xs):
        old = None
        for k, z in enumerate(surfaces):
            p = (float(x), float(z(x, 0.0)), 0.0)
            if old is None or p[1] - old[1] > 1e-12:
                X.append(p)
                old = p
            at[i, k] = len(X) - 1
    T, U = [], []
    for i in range(len(xs) - 1):
        for k, u in enumerate(units):
            if callable(u):
                u = u((xs[i] + xs[i + 1]) / 2.0, 0.0)
            a, b = at[i, k], at[i + 1, k]
            c, d = at[i + 1, k + 1], at[i, k + 1]
            cell = ((a, b, c), (a, c, d))
            if middle and len({a, b, c, d}) == 4:
                m = len(X)
                X.append(tuple(sum(X[v][e] for v in (a, b, c, d)) / 4.0
                               for e in range(3)))
                cell = ((a, b, m), (b, c, m), (c, d, m), (d, a, m))
            for t in cell:
                if len(set(t)) == 3:
                    T.append(t)
                    U.append(u)
    if move:
        X = [move(p) for p in X]
    return X, T, U


def lines(a, b, n):
    """n + 1 grid lines from a to b."""
    return [a + (b - a) * i / n for i in range(n + 1)]


def turn(ax, ay, shift=(0.0, 0.0, 0.0)):
    """A move: turned by ax degrees about x, then by ay about y, then
    shifted."""
    cx, sx = math.cos(math.radians(ax)), math.sin(math.radians(ax))
    cy, sy = math.cos(math.radians(ay)), math.sin(math.radians(ay))

    def move(p):
        """the point p after it"""
        x, y, z = p[0], cx * p[1] - sx * p[2], sx * p[1] + cx * p[2]
        x, z = cy * x + sy * z, -sy * x + cy * z
        return x + shift[0], y + shift[1], z + shift[2]
    return move


def write_avs(path, X, T, U):
    """A mesh of tets or triangles as an AVS file; the unit is the cell's
    material. (AVS has the vertices of a tet in the other order: LaGriT
    swaps the second and the third when it reads and when it writes.)"""
    with open(path, 'w') as f:
        f.write('%d %d 0 0 0\n' % (len(X), len(T)))
        for i, p in enumerate(X):
            f.write('%d %.17g %.17g %.17g\n' % ((i + 1,) + tuple(p)))
        for i, (t, u) in enumerate(zip(T, U)):
            if len(t) == 3:
                f.write('%d %d tri %d %d %d\n' % (
                    i + 1, u, t[0] + 1, t[1] + 1, t[2] + 1))
                continue
            f.write('%d %d tet %d %d %d %d\n'
                    % (i + 1, u, t[0] + 1, t[2] + 1, t[1] + 1, t[3] + 1))


def read_avs(path):
    """An AVS file as LaGriT writes it.
    Out: X, tets or triangles, units, {vertex attribute: values}"""
    with open(path) as f:
        n, m, k = (int(w) for w in f.readline().split()[:3])
        X = [tuple(float(w) for w in f.readline().split()[1:4])
             for _ in range(n)]
        T, U = [], []
        for _ in range(m):
            w = f.readline().split()
            U.append(int(w[1]))
            t = [int(v) - 1 for v in w[3:]]
            T.append((t[0], t[2], t[1], t[3]) if len(t) == 4 else tuple(t))
        att = {}
        if k:
            f.readline()
            names = [f.readline().split(',')[0].strip() for _ in range(k)]
            rows = [f.readline().split()[1:] for _ in range(n)]
            for i, a in enumerate(names):
                att[a] = [float(r[i]) for r in rows]
    return X, T, U, att


def flat_area(X, t):
    """The area of a triangle, over 0 if it goes counterclockwise."""
    return cross(sub(X[t[1]], X[t[0]]), sub(X[t[2]], X[t[0]]))[2] / 2.0


def size(X, t):
    """The volume of a tet, the area of a triangle."""
    return volume(X, t) if len(t) == 4 else flat_area(X, t)


def side_size(X, f):
    """The area of a tet's face, the length of a triangle's edge."""
    if len(f) == 3:
        return area(X, f)
    d = sub(X[f[1]], X[f[0]])
    return math.sqrt(dot(d, d))


def volumes(X, T, U):
    """{unit: volume}; of triangles {unit: area}, whichever way they go"""
    v = {}
    for t, u in zip(T, U):
        a = size(X, t)
        v[u] = v.get(u, 0.0) + (a if len(t) == 4 else abs(a))
    return v


def faces(T):
    """{a face's three vertices, sorted: the tets on it}; for triangles:
    {an edge's two vertices: the triangles on it}"""
    f = {}
    for i, t in enumerate(T):
        for k in FACES if len(t) == 4 else ((0, 1), (1, 2), (2, 0)):
            f.setdefault(tuple(sorted(t[a] for a in k)), []).append(i)
    return f
