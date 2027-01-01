"""surfdraw.py: pictures of triangle surfaces with materials, for the test
pages. Python 3 standard library only.

A surface S is (P, T, c0, c1): vertices, triangles, and the material on the
side that each triangle's normal points to, and on the other; 0: outside.

surface_view  the surface from outside, shaded
region_cut    a cut at one y: the materials in colors, with their numbers
"""

import math

# colors of the materials (light, dark)
COLORS = [('#8ecae6', '#3f7f9f'), ('#ffd166', '#b3872a'),
          ('#a8dba8', '#4f8f4f'), ('#f4a6a6', '#a85a5a'),
          ('#c8b6ff', '#7a66b8'), ('#ffb77a', '#b36f33'),
          ('#9bd1c9', '#4f8a82'), ('#e8c7e0', '#9a6f90')]


def sub(u, v):
    return tuple(a - b for a, b in zip(u, v))


def dot(u, v):
    return sum(a * b for a, b in zip(u, v))


def cross(u, v):
    return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2],
            u[0] * v[1] - u[1] * v[0])


def surface_view(s, S, box, mark=(), at=None):
    """Draw the surface S into box (x, y, width, height), seen from the front
    and a little above: the far triangles first, each darker the more it is
    turned away from the light. mark: triangles to show in red through all
    others; at: a place for a dot"""
    P, T, c0, c1 = S
    # eye: toward the viewer; right and up: the axes of the picture
    eye = (-0.45, -0.80, 0.40)
    k = math.sqrt(dot(eye, eye))
    eye = tuple(x / k for x in eye)
    k = math.hypot(eye[0], eye[1])
    right = (-eye[1] / k, eye[0] / k, 0.0)
    up = cross(eye, right)
    light = (-0.25, -0.60, 0.76)
    q = [(dot(p, right), dot(p, up), dot(p, eye)) for p in P]
    lo = [min(p[k] for p in q) for k in (0, 1)]
    hi = [max(p[k] for p in q) for k in (0, 1)]
    f = min(box[2] / (hi[0] - lo[0]), box[3] / (hi[1] - lo[1]))
    x0 = box[0] + (box[2] - f * (hi[0] - lo[0])) / 2
    tri = []
    for t, a, b in zip(T, c0, c1):
        n = cross(sub(P[t[1]], P[t[0]]), sub(P[t[2]], P[t[0]]))
        n = tuple(x / max(math.sqrt(dot(n, n)), 1e-300) for x in n)
        if a:                       # the material is on the normal's side
            n, a, b = tuple(-x for x in n), b, a
        if a or dot(n, eye) <= 0:
            continue                # inside, or facing away
        tri.append((sum(q[v][2] for v in t), t, b, abs(dot(n, light))))
    for _, t, m, w in sorted(tri):
        c = [round(u + w * (v - u)) for u, v in zip(
            *([int(h[i:i + 2], 16) for i in (1, 3, 5)]
              for h in COLORS[(m - 1) % len(COLORS)][::-1]))]
        s.polygon([(x0 + f * (q[v][0] - lo[0]),
                    box[1] + f * (hi[1] - q[v][1])) for v in t],
                  fill='#%02x%02x%02x' % tuple(c), stroke='#4a5a66',
                  width=0.4)
    for k in mark:
        s.polygon([(x0 + f * (q[v][0] - lo[0]),
                    box[1] + f * (hi[1] - q[v][1])) for v in T[k]],
                  fill='#d1242f', stroke='#d1242f', width=1.2, opacity=0.35)
    if at:
        s.circle(x0 + f * (dot(at, right) - lo[0]),
                 box[1] + f * (hi[1] - dot(at, up)), 3.5, fill='#222')


def region_cut(s, S, y, box, names=12):
    """Draw the cut of S at y into box (x, y, width, height): every material
    in its color, and its number in it if there are at most names of them. y
    must not be that of a vertex."""
    P, T, c0, c1 = S
    lo = [min(p[k] for p in P) for k in (0, 2)]
    hi = [max(p[k] for p in P) for k in (0, 2)]
    f = min(box[2] / (hi[0] - lo[0]), box[3] / (hi[1] - lo[1]))
    x0 = box[0] + (box[2] - f * (hi[0] - lo[0])) / 2

    def at(e):
        """where the edge e crosses the cut, in the picture"""
        a, b = (P[v] for v in e)
        u = (y - a[1]) / (b[1] - a[1])
        return (x0 + f * (a[0] + u * (b[0] - a[0]) - lo[0]),
                box[1] + f * (hi[1] - a[2] - u * (b[2] - a[2])))
    # material: for every crossed edge, the edges it is joined to
    near = {}
    for t, a, b in zip(T, c0, c1):
        e = [tuple(sorted((t[k], t[k - 1]))) for k in range(3)
             if (P[t[k]][1] > y) != (P[t[k - 1]][1] > y)]
        if len(e) == 2 and a != b:
            for m in {a, b} - {0}:
                near.setdefault(m, {}).setdefault(e[0], []).append(e[1])
                near[m].setdefault(e[1], []).append(e[0])
    for m, N in sorted(near.items()):
        rings = []
        while N:
            e = first = next(iter(N))
            ring = []
            while True:
                ring.append(at(e))
                n = N[e].pop()
                N[n].remove(e)
                for q in (e, n):
                    if q in N and not N[q]:
                        del N[q]
                e = n
                if e == first:
                    break
            rings.append(ring)
        s.rings(rings, fill=COLORS[(m - 1) % len(COLORS)][0],
                stroke='#4a5a66', width=1.0)
        if len(near) > names:
            continue
        # the number: where there is most room around it
        best = (4.0, None)
        x = [p[0] for r in rings for p in r]
        z = [p[1] for r in rings for p in r]
        side = [(r[k - 1], r[k]) for r in rings for k in range(len(r))]
        for i in range(1, 24):
            for j in range(1, 24):
                p = (min(x) + i * (max(x) - min(x)) / 24,
                     min(z) + j * (max(z) - min(z)) / 24)
                if sum((a[1] > p[1]) != (b[1] > p[1]) and
                       p[0] < a[0] + (p[1] - a[1]) * (b[0] - a[0]) /
                       (b[1] - a[1]) for a, b in side) % 2 == 0:
                    continue
                d = min(gap(p, a, b) for a, b in side)
                if d > best[0]:
                    best = (d, p)
        if best[1]:
            s.text(best[1][0], best[1][1] + 5, str(m), size=14, bold=True,
                   anchor='middle')


def gap(p, a, b):
    """distance from p to the segment a-b, in the plane"""
    u = (b[0] - a[0], b[1] - a[1])
    w = dot(u, u)
    t = max(0.0, min(1.0, dot(sub(p, a), u) / w)) if w else 0.0
    return math.hypot(p[0] - a[0] - t * u[0], p[1] - a[1] - t * u[1])
