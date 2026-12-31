"""make_plc_labels_figure.py: the example and the figure of compute /
plc_labels in COMPUTE.md. Python 3 standard library.

  python3 -I make_plc_labels_figure.py input DIR
      writes DIR/surface.inp and DIR/example.lgi: run lagrit < example.lgi
      in DIR
  python3 -I make_plc_labels_figure.py draw DIR
      writes plc_labels_sides.svg here, from what the example wrote

surface.inp: a box of two layers, a lens and a hollow in the lower one,
without materials and with half of its triangles turned over.
"""

import math
import os
import random
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, *['..'] * 5, 'test', 'suite')
sys.path[:0] = [os.path.join(SUITE, x) for x in (
    'test_cv_check', 'cv_dual_tools')]
import cvlib as C  # noqa: E402
from svgdraw import Svg  # noqa: E402

LGI = """* the surface has triangles only
read / avs / surface.inp / mo_plc
compute / plc_labels / mo_plc
dump / avs / labels.inp / mo_plc
*
* region 1 is the hollow: 0, as outside
eltset / e_normal / itetclr0 / eq / 1
cmo / setatt / mo_plc / itetclr0 / eltset, get, e_normal / 0
eltset / e_other / itetclr1 / eq / 1
cmo / setatt / mo_plc / itetclr1 / eltset, get, e_other / 0
*
compute / plc_check / mo_plc
createpts / conforming_voronoi / mo_vor / mo_plc / h_ceiling, 0.2 / &
  imt_id_ghost, 99
connect / exact / noadd
compute / cv_check / mo_vor / mo_plc / exclude, 99
finish
"""
COLOR = {1: '#ffffff', 2: '#e8d8b0', 3: '#c98b8b',
         4: '#b7d3b0'}


def write_input(d):
    h = [i / 4 for i in range(17)]
    P, T, _, _ = C.voxel_surface(
        h, h[:9], h[:13], lambda x, y, z:
        9 if 2.5 < x < 3.25 and 0.75 < y < 1.25 and 0.5 < z < 1 else
        1 if z < 2 else 2)
    # the lens: a flat ellipsoid
    Q, S = C.icosphere(1.0, 4)
    T += [tuple(v + len(P) for v in t) for t in S]
    P += [(1.3 + 0.8 * x, 1.0 + 0.7 * y, 1.2 + 0.35 * z) for x, y, z in Q]
    rnd = random.Random(1)
    T = [(t[0], t[2], t[1]) if rnd.random() < 0.5 else t for t in T]
    C.write_surface(os.path.join(d, 'surface.inp'), P, T)
    with open(os.path.join(d, 'example.lgi'), 'w') as f:
        f.write(LGI)


def loops(seg):
    """Closed polygons from line pieces ((x, z), (x, z))."""
    def key(p):
        return round(p[0], 6), round(p[1], 6)
    at = {}
    for a, b in seg:
        at.setdefault(key(a), []).append(key(b))
        at.setdefault(key(b), []).append(key(a))
    out = []
    while any(at.values()):
        p = next(k for k, v in at.items() if v)
        poly = [p]
        while at[p]:
            q = at[p].pop()
            at[q].remove(p)
            poly.append(q)
            p = q
        out.append(poly)
    return out


def draw(d):
    s = Svg(900, 330)
    # left: an edge seen from its end, three triangles, their sides
    x0, y0, r = 190.0, 180.0, 120.0
    s.text(30, 24, 'An edge seen from its end, three triangles on it', 14)
    ang = [math.radians(a) for a in (90, 200, 345)]
    names = 'ABC'
    fill = ('#e8d8b0', '#b7d3b0', '#c98b8b')
    for i, a in enumerate(ang):
        b = ang[(i + 1) % 3] + (2 * math.pi if i == 2 else 0)
        n = 24
        pts = [(x0, y0)] + [(x0 + r * math.cos(a + (b - a) * k / n),
                             y0 - r * math.sin(a + (b - a) * k / n))
                            for k in range(n + 1)]
        s.polygon(pts, fill=fill[i])
        # the two sides that face each other are joined
        q = [(x0 + 62 * math.cos(a + (b - a) * k / n),
              y0 - 62 * math.sin(a + (b - a) * k / n))
             for k in range(2, n - 1)]
        s.polyline(q, color='#1f4e9c', width=2.0)
        for p in (q[0], q[-1]):
            s.circle(p[0], p[1], 4, fill='#1f4e9c')
        m = (a + b) / 2
        s.text(x0 + 88 * math.cos(m), y0 - 88 * math.sin(m) + 5,
               'region ' + names[i], 13, 'middle')
    for a in ang:
        s.line(x0, y0, x0 + r * math.cos(a), y0 - r * math.sin(a), '#222',
               3.0)
    s.circle(x0, y0, 5, fill='#222')
    s.text(30, 320, 'blue: two sides that face each other are joined', 13,
           color='#1f4e9c')

    # right: the section y = 1 of the example, with LaGriT's numbers
    P, T, _, A = C.read_avs(os.path.join(d, 'labels.inp'))
    seg = {}
    y = 1.0 + 1e-7
    for t, a, b in zip(T, A['itetclr0'], A['itetclr1']):
        q = []
        for i in range(3):
            u, v = P[t[i]], P[t[(i + 1) % 3]]
            if (u[1] < y) != (v[1] < y):
                w = (y - u[1]) / (v[1] - u[1])
                q.append((u[0] + w * (v[0] - u[0]),
                          u[2] + w * (v[2] - u[2])))
        if len(q) == 2:
            for m in (a, b):
                seg.setdefault(int(m), []).append(q)

    def at(p):
        return 450 + 100 * p[0], 300 - 85 * p[1]
    s.text(450, 24, 'A section through the example: the numbers', 14)
    mid = {}
    for m in (2, 4, 3, 1):               # the inner ones over the outer
        poly = max(loops(seg[m]), key=lambda q: max(x for x, _ in q) -
                   min(x for x, _ in q))
        s.polygon([at(p) for p in poly], fill=COLOR[m], stroke='#222',
                  width=2.0)
        mid[m] = [(max(p[i] for p in poly) + min(p[i] for p in poly)) / 2
                  for i in (0, 1)]
    mid[2] = [2.0, 0.3]
    for m, p in mid.items():
        x, z = at(p)
        s.text(x, z + 6, str(m), 18, 'middle')
    s.text(427, 175, '0', 18, 'middle')
    s.text(865, 175, '0', 18, 'middle')
    s.save(os.path.join(HERE, 'plc_labels_sides.svg'))


if __name__ == '__main__':
    if len(sys.argv) != 3 or sys.argv[1] not in ('input', 'draw'):
        sys.exit(__doc__)
    (write_input if sys.argv[1] == 'input' else draw)(sys.argv[2])
