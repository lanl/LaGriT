"""tricross.py: what two triangles, or two segments, have in common, in
exact fractions.

Python 3 standard library only. Slow and simple, for the checkers: LaGriT
decides the same with src/lg_tri_cross.c, which is written differently.
"""

from fractions import Fraction


def cross(u, v):
    return [u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2],
            u[0] * v[1] - u[1] * v[0]]


def dot(u, v):
    return sum(a * b for a, b in zip(u, v))


def sub(u, v):
    return [a - b for a, b in zip(u, v)]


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


def common(A, B):
    """Points that span what A and B have in common, two triangles in space
    or two segments in the plane. Exact."""
    A = [[Fraction(x) for x in p] for p in A]
    B = [[Fraction(x) for x in p] for p in B]
    if len(A) == 2:
        # as triangles that stand on the plane: the third vertex above
        up = [0, 0, 1]
        A, B = ([[*p[:2], Fraction(0)] for p in S] for S in (A, B))
        n = cross(sub(A[1], A[0]), up)
        d = [dot(n, sub(p, A[0])) for p in B]
        if d[0] == d[1] == 0:       # on one line: their places along it
            u = sub(A[1], A[0])
            a = [dot(u, sub(p, A[0])) for p in A + B]
            return [p for p, x in zip(A + B, a)
                    if max(min(a[:2]), min(a[2:])) <= x <=
                    min(max(a[:2]), max(a[2:]))]
        if d[0] == d[1] or not 0 <= d[0] / (d[0] - d[1]) <= 1:
            return []
        t = d[0] / (d[0] - d[1])
        p = [x + t * (y - x) for x, y in zip(*B)]
        u = sub(A[1], A[0])
        return [p] if 0 <= dot(u, sub(p, A[0])) <= dot(u, u) else []
    out = []
    for S, T in ((A, B), (B, A)):
        n = cross(sub(T[1], T[0]), sub(T[2], T[0]))
        d = [dot(n, sub(p, T[0])) for p in S]
        if not any(d):              # in one plane: what S leaves of T
            i, j = [k for k in range(3) if k != max(
                range(3), key=lambda k: abs(n[k]))]
            Q = [(p[i], p[j], *p) for p in T]
            turn = ((S[1][i] - S[0][i]) * (S[2][j] - S[0][j]) -
                    (S[1][j] - S[0][j]) * (S[2][i] - S[0][i]))
            for k in range(3):
                a, b = S[k], S[(k + 1) % 3]
                x, y = b[j] - a[j], a[i] - b[i]
                if turn < 0:
                    x, y = -x, -y
                Q = clip([q[:2] for q in Q], x, y, x * a[i] + y * a[j])
            m = max(range(3), key=lambda k: abs(n[k]))
            for q in Q:             # back into space
                p = [0, 0, 0]
                p[i], p[j] = q
                p[m] = T[0][m] - (n[i] * (q[0] - T[0][i]) +
                                  n[j] * (q[1] - T[0][j])) / n[m]
                out.append(p)
            return out
        for k in range(3):
            e, f = d[k], d[(k + 1) % 3]
            if e == f or not 0 <= e / (e - f) <= 1:
                continue
            t = e / (e - f)
            p = [x + t * (y - x) for x, y in zip(S[k], S[(k + 1) % 3])]
            if all(dot(n, cross(sub(T[(i + 1) % 3], T[i]),
                                    sub(p, T[i]))) >= 0 for i in range(3)):
                out.append(p)
    return out


def apart(A, B, big):
    """In floating point, for speed: is triangle B well to one side of the
    plane of A, but for vertices that both have? big: the largest
    coordinate. (Then they have nothing else in common.)"""
    u, v = sub(A[1], A[0]), sub(A[2], A[0])
    n = cross(u, v)
    size = dot(n, n) ** 0.5
    near = 1e-6 * max(dot(u, u), dot(v, v)) ** 0.5 + 1e-12 * big
    h = [dot(n, sub(p, A[0])) for p in B if p not in A]
    return min(h) > near * size or max(h) < -near * size


def crossing(P, T, flat=Fraction(1, 10**10)):
    """The pairs of triangles (i, j), i < j, that have a point in common that
    is no common vertex and not on a common edge. Every pair whose boxes
    touch is tested. Triangles of no area (height under flat x the longest
    side, as plc_check has it) and the same triangle twice are left out."""
    X = [[[Fraction(x) for x in P[v]] for v in t] for t in T]
    good = []
    for t in X:
        n = cross(sub(t[1], t[0]), sub(t[2], t[0]))
        side = max(dot(e, e) for e in (sub(t[k], t[k - 1]) for k in range(3)))
        good.append(dot(n, n) > (flat * side) ** 2)
    box = [([min(c) for c in zip(*t)], [max(c) for c in zip(*t)]) for t in X]
    order = sorted((b[0][0], i) for i, b in enumerate(box) if good[i])
    big = max(abs(x) for p in P for x in p)
    out = set()
    for k, (_, i) in enumerate(order):
        for low, j in order[k + 1:]:
            if low > box[i][1][0]:
                break
            if any(box[i][1][c] < box[j][0][c] or box[j][1][c] < box[i][0][c]
                   for c in (1, 2)):
                continue
            A, B = ([P[v] for v in T[q]] for q in (i, j))
            if not set(T[i]) == set(T[j]) and (
                    apart(A, B, big) or apart(B, A, big)):
                continue
            both = [p for p in X[i] if p in X[j]]
            if len(both) == 3:
                continue
            for p in common(X[i], X[j]):
                # along the common edge everything is fine: what spans it
                # are its two ends
                if p not in both:
                    out.add((min(i, j), max(i, j)))
                    break
    return out
