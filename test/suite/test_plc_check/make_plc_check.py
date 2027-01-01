"""make_plc_check.py WORK: the decks and surfaces of test_plc_check.

Python 3 standard library only. cases.txt says what each deck is for.
"""

import math
import os
import random
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import plclib as L  # noqa: E402
from plclib import C  # noqa: E402

ALL = """read / avs / {n}.inp / plc
compute / plc_check / plc / lines, ln / corners, co / patch, ipatch{more}
dump / avs / {n}_lines.inp / ln
dump / avs / {n}_corners.inp / co
dump / avs / {n}_out.inp / plc
cmo / delete / plc
"""


def cube(n):
    s = [i / n for i in range(n + 1)]
    return C.voxel_surface(s, s, s, lambda x, y, z: 1)


def fault(o=(0.0, 0.0, 0.0)):
    """Blocks: a fault at x = 2 lifts the interface from z = 1 to 1.25,
    and a block of material 3 lies 0.25 under the top."""
    def mat(x, y, z):
        x, y, z = x - o[0], y - o[1], z - o[2]
        if 2.5 < x < 3.5 and 1 < y < 2 and 1.75 < z < 2.75:
            return 3
        return 1 if z < (1 if x < 2 else 1.25) else 2
    return C.voxel_surface([o[0] + i / 2 for i in range(9)],
                           [o[1] + i / 2 for i in range(7)],
                           [o[2] + z for z in (0, 0.5, 1, 1.25, 1.75, 2.25,
                                               2.75, 3)], mat)


def layers(*z):
    """A box of 1 x 1 with a unit between every two of the heights z."""
    s = [i / 4 for i in range(5)]
    return C.voxel_surface(s, s, list(z), lambda x, y, t: sum(
        t > q for q in z))


def bars(*units):
    """Bars along y, 1 long. Each unit: a polygon in x and z, its vertices
    counterclockwise seen from the front; the first one sees all others
    without a side in the way. Unit k is material k + 1."""
    P, at, side, T, c0, c1 = [], {}, {}, [], [], []
    for u, poly in enumerate(units):
        for q in poly:
            if q not in at:
                at[q] = len(P)
                P += [(q[0], 0.0, q[1]), (q[0], 1.0, q[1])]
        k = [at[q] for q in poly]
        for a, b in zip(k[1:-1], k[2:]):        # front and back
            T += [(k[0], a, b), (k[0] + 1, b + 1, a + 1)]
            c0 += [0, 0]
            c1 += [u + 1, u + 1]
        for a, b in zip(k, k[1:] + k[:1]):
            side.setdefault((min(a, b), max(a, b)), []).append((a, b, u + 1))
    for s in side.values():
        a, b, u = s[0]
        out = s[1][2] if len(s) > 1 else 0
        T += [(a, a + 1, b), (b, a + 1, b + 1)]
        c0 += [out, out]
        c1 += [u, u]
    return P, T, c0, c1


def pinch(degrees):
    """A unit that ends in a wedge between two others"""
    z = 1 + 3 * math.tan(math.radians(degrees))
    return bars([(0.0, 0.0), (4.0, 0.0), (4.0, 1.0), (1.0, 1.0), (0.0, 1.0)],
                [(4.0, z), (1.0, 1.0), (4.0, 1.0)],
                [(4.0, 2.0), (0.0, 2.0), (0.0, 1.0), (1.0, 1.0), (4.0, z)])


def heap(kind, seed, o=(443000.0, 3699000.0, 1700.0)):
    """60 triangles between random points: of a grid of 4 x 4 x 4, of a grid
    in one plane, anywhere, or of a grid in a tilted plane at UTM
    coordinates, where rounding moves them out of it by a little."""
    r = random.Random(seed)
    P = []
    while len(P) < 24:
        a, b, c = (r.randint(0, 4) for _ in range(3))
        q = {'grid': (float(a), float(b), float(c)),
             'plane': (float(a), float(b), 0.0),
             'free': (r.random(), r.random(), r.random()),
             'utm': (o[0] + a * 0.1, o[1] + b * 0.1,
                     o[2] + 0.03 * a + 0.07 * b)}[kind]
        if q not in P:
            P.append(q)
    return P, [tuple(r.sample(range(len(P)), 3)) for _ in range(60)]


def boxes(*lohi):
    """Boxes that know nothing of each other, one material each"""
    P, T, c1 = [], [], []
    for u, (lo, hi) in enumerate(lohi):
        n = len(P)
        V, F = C.voxel_surface(*([a, b] for a, b in zip(lo, hi)),
                               lambda x, y, z: 1)[:2]
        P += V
        T += [tuple(n + v for v in t) for t in F]
        c1 += [u + 1] * len(F)
    return P, T, [0] * len(T), c1


def folded(high=0.12, half=0.002):
    """A ball with a fold: along one edge of its surface a thin fin of four
    triangles stands up, this high, and two times half wide at its foot. The
    ball is turned so that it is seen in the pictures."""
    P, T = C.icosphere(1.0, 3)
    P = [(p[0], -p[1], -p[2]) for p in P]
    a, b, c = T[0]
    k = next(i for i, t in enumerate(T) if i and a in t and b in t)
    d = next(v for v in T[k] if v not in (a, b))
    mid = [(x + y) / 2 for x, y in zip(P[a], P[b])]
    u = C.sub(P[c], P[d])
    u = [x / math.sqrt(C.dot(u, u)) for x in u]
    up = [x / math.sqrt(C.dot(mid, mid)) for x in mid]
    m, n, top = len(P), len(P) + 1, len(P) + 2
    P = P + [tuple(x + half * y for x, y in zip(mid, u)),
             tuple(x - half * y for x, y in zip(mid, u)),
             tuple(x + high * y for x, y in zip(mid, up))]
    T = [t for i, t in enumerate(T) if i not in (0, k)]
    T += [(m, b, c), (a, m, c), (n, a, d), (b, n, d),
          (a, top, m), (m, top, b), (b, top, n), (n, top, a)]
    return P, T, [0] * len(T), [1] * len(T)


CROSS = """read / avs / {n}.inp / plc
compute / plc_check / plc
cmo / delete / plc
"""
BALLS = """read / avs / {n}.inp / plc
compute / plc_check / plc / h_ceiling, {h} / ball_size, size{more}
dump / avs / {n}_out.inp / plc
createpts / conforming_voronoi / vor / plc / h_ceiling, {h}{more}
cmo / delete / plc
"""
THIN = """read / avs / {n}.inp / plc
compute / plc_check / plc / t_min, {t} / thin, th
dump / avs / {n}_thin.inp / th
cmo / delete / plc
cmo / delete / th
"""


def main(work):
    def deck(name, text):
        with open(os.path.join(work, name + '.lgi'), 'w') as f:
            f.write(text + 'finish\n')

    def put(name, S):
        C.write_surface(os.path.join(work, name + '.inp'), *S)

    def lab(S, a=0, b=1):
        """one closed material, outward normals"""
        return S + ([a] * len(S[1]), [b] * len(S[1]))

    # whole surfaces, each analyzed by the checker
    put('pc01', cube(3))
    deck('pc01_cube', ALL.format(n='pc01', more=''))
    put('pc02', fault())
    deck('pc02_fault', ALL.format(n='pc02', more=''))
    put('pc03_cylinder', lab(L.prism(24, m=2)))
    put('pc03_sphere', lab(C.icosphere(1.0, 2)))
    deck('pc03_smooth', ALL.format(n='pc03_cylinder', more='') +
         ALL.format(n='pc03_sphere', more=''))
    # 12 sides turn by 30 degrees, 10 sides by 36
    put('pc04_12', lab(L.prism(12)))
    put('pc04_12b', lab(L.prism(12)))
    put('pc04_10', lab(L.prism(10)))
    put('pc04_10b', lab(L.prism(10)))
    deck('pc04_angles', ALL.format(n='pc04_12', more='') +
         ALL.format(n='pc04_12b', more=' / sharp_angle, 29.9') +
         ALL.format(n='pc04_10', more='') +
         ALL.format(n='pc04_10b', more=' / sharp_angle, 40'))

    # pc05: one triangle of the outside left out; one of an interface
    P, T, a, b = fault()

    def without(k):
        return P, T[:k] + T[k + 1:], a[:k] + a[k + 1:], b[:k] + b[k + 1:]
    k = next(i for i in range(len(T)) if (a[i], b[i]) == (0, 2))
    put('pc05_outside', without(k))
    k = next(i for i in range(len(T)) if (a[i], b[i]) == (1, 2))
    put('pc05_inside', without(k))
    deck('pc05_holes', ALL.format(n='pc05_outside', more='') +
         ALL.format(n='pc05_inside', more=''))

    # pc06: the two materials of one interface triangle swapped (it
    # still closes); two triangles with a wrong material, one on each
    # side; all swapped
    k, j = [[i for i in range(len(T)) if (a[i], b[i]) == (1, 2)][n]
            for n in (7, 40)]
    x, y = list(a), list(b)
    x[k], y[k] = y[k], x[k]
    put('pc06_swapped', (P, T, x, y))
    x = list(a)
    y = list(b)
    x[k] = 3
    y[j] = 3
    put('pc06_wrong', (P, T, x, y))
    put('pc06_inside_out', (P, T, b, a))
    deck('pc06_materials', ALL.format(n='pc06_swapped', more='') +
         ALL.format(n='pc06_wrong', more='') +
         ALL.format(n='pc06_inside_out', more=''))

    # pc07: bad geometry, one kind at a time
    V, F, c, d = cube(3)
    # a vertex in the middle of an edge, joined to it by a triangle of
    # zero area
    i = next(k for k in range(len(F)) if k > 20)
    u, v, w = F[i]
    m = tuple((s + t) / 2 for s, t in zip(V[u], V[v]))
    n = len(V)
    put('pc07_flat', (V + [m], F[:i] + F[i + 1:] +
                      [(u, n, w), (n, v, w), (u, v, n)],
                      c[:i] + c[i + 1:] + [c[i]] * 3,
                      d[:i] + d[i + 1:] + [d[i]] * 3))
    put('pc07_twice', (V, F + [F[5]], c + [c[5]], d + [d[5]]))
    # the top of the cube with its own vertices: a seam all around
    top = {k for k, p in enumerate(V) if p[2] == 1}
    new = {k: n + j for j, k in enumerate(sorted(top))}
    put('pc07_seam', (V + [V[k] for k in sorted(top)],
                      [tuple(new[k] for k in t) if set(t) <= top else t
                       for t in F], c, d))
    put('pc07_unused', (V + [(0.5, 0.5, 0.5), (2.0, 0.0, 0.0)], F, c, d))
    deck('pc07_geometry', ''.join(
        ALL.format(n='pc07_' + s, more='')
        for s in ('flat', 'twice', 'seam', 'unused')))

    put('pc08', fault((5e5, 3.6e6, 1024.0)))
    deck('pc08_utm', ALL.format(n='pc08', more=''))

    # pc09: no materials: a cube; a cube with some triangles turned over;
    # a cube without its top; the fault
    rnd = random.Random(9)
    put('pc09_cube', (V, F))
    put('pc09_turned', (V, [(t[0], t[2], t[1]) if rnd.random() < 0.1 else t
                            for t in F]))
    put('pc09_open', (V, [t for t in F if not set(t) <= top]))
    # three triangles meet where the interface touches the outside
    put('pc09_contact', fault()[:2])
    deck('pc09_no_materials', ''.join(
        ALL.format(n='pc09_' + s, more='')
        for s in ('cube', 'turned', 'open', 'contact')))

    # pc10: the options alone and in any order; what changes and what
    # does not
    put('pc10', fault())
    deck('pc10_options', """read / avs / pc10.inp / plc
dump / avs / pc10_before.inp / plc
cmo / create / other
compute / plc_check / plc
compute / plc_check / plc / corners, co / sharp_angle, 30. / lines, ln
cmo / status / brief
dump / avs / pc10_after.inp / plc
dump / avs / pc10_lines1.inp / ln
dump / avs / pc10_corners1.inp / co
compute / plc_check / plc / sharp_angle, 30 / patch, ip / lines, ln &
 / corners, co
dump / avs / pc10_lines2.inp / ln
dump / avs / pc10_corners2.inp / co
compute / plc_check / plc / patch, ip
compute / plc_check / plc / patch, itetclr
dump / avs / pc10_out.inp / plc
cmo / select / other
compute / plc_check / plc / patch, ip
cmo / status / brief
""")

    # pc12: two rare surfaces. A roof whose ridge goes on straight
    # through the vertex v = 1, and a flat disc around v that shares only
    # one half of the ridge: 4 triangles there and 2 on the other half,
    # so v is a corner. And two triangles, the same one twice.
    V = [(-1.0, 0.0, 0.0), (0.0, 0.0, 0.0), (1.0, 0.0, 0.0),
         (0.0, 1.0, -1.0), (0.0, -1.0, -1.0)]
    F = [(0, 1, 3), (1, 2, 3), (0, 4, 1), (1, 4, 2)]
    rim = [0]
    for s in (252, 324, 36, 108):
        rim.append(len(V))
        V.append((math.cos(math.radians(s)), math.sin(math.radians(s)), 0.0))
    F += [(1, rim[i], rim[(i + 1) % 5]) for i in range(5)]
    put('pc12_ridge', (V, F))
    put('pc12_twice', ([(0.0, 0.0, 0.0), (1.0, 0.0, 0.0), (0.0, 1.0, 0.0)],
                       [(0, 1, 2), (0, 1, 2)]))
    deck('pc12_rare', ALL.format(n='pc12_ridge', more='') +
         ALL.format(n='pc12_twice', more=''))

    # pc13: t_min. A layer 0.1 thick; wedges a little under and over the 15
    # degrees at which two parts may open; a tube, a patch that faces itself
    for n in 'abc':
        put('pc13_layer_' + n, layers(0.0, 1.0, 1.1, 2.0))
    put('pc13_wedge_14', lab(L.wedge(14.0)))
    put('pc13_wedge_16', lab(L.wedge(16.0)))
    put('pc13_tube_a', lab(L.prism(20, h=6.0)))
    put('pc13_tube_b', lab(L.prism(20, h=6.0)))
    # the tube with every third triangle turned over, its materials with it
    V, F, c, d = lab(L.prism(20, h=6.0))
    k = [i % 3 == 0 for i in range(len(F))]
    put('pc13_tube_c', (V, [(t[0], t[2], t[1]) if q else t
                            for t, q in zip(F, k)],
                        [1 if q else 0 for q in k],
                        [0 if q else 1 for q in k]))
    put('pc13_pillow', lab(L.pillow()))
    deck('pc13_t_min', ''.join(THIN.format(n='pc13_' + n, t=t) for n, t in (
        ('layer_a', 0.2), ('layer_b', 0.1001), ('layer_c', 0.0999),
        ('wedge_14', 0.1), ('wedge_16', 0.1), ('tube_a', 1.5),
        ('tube_b', 2.1), ('tube_c', 2.1), ('pillow', 0.3))))

    # pc14: the fault and the block, also at UTM coordinates and without
    # materials
    put('pc14_fault', fault())
    put('pc14_utm', fault((5e5, 3.6e6, 1024.0)))
    put('pc14_plain', fault()[:2])
    deck('pc14_t_min_fault', ''.join(
        THIN.format(n='pc14_' + n, t=0.3) for n in ('fault', 'utm', 'plain')))

    # pc15: how thick is each material? Layers 1, 0.1 and 0.9 thick; a ball
    # and a tube with a third of its triangles turned over; the cube with
    # vertices at its corners only
    put('pc15_layers', layers(0.0, 1.0, 1.1, 2.0))
    put('pc15_ball', lab(C.icosphere(1.0, 3)))
    V, F, c, d = lab(L.prism(40, h=6.0, m=6))
    k = [i % 3 == 0 for i in range(len(F))]
    put('pc15_tube', (V, [(t[0], t[2], t[1]) if q else t
                          for t, q in zip(F, k)],
                      [1 if q else 0 for q in k],
                      [0 if q else 1 for q in k]))
    put('pc15_corners', cube(1))
    deck('pc15_thickness', ''.join(
        ALL.format(n='pc15_' + n, more='')
        for n in ('layers', 'ball', 'tube', 'corners')))

    # pc16: the smallest angle: a unit that pinches out between two others,
    # on both sides of 10 degrees; a block with a crack as narrow as that
    put('pc16_wide', pinch(10.1))
    put('pc16_narrow', pinch(9.9))
    z = 1 + 3 * math.tan(math.radians(2.0))
    put('pc16_crack', bars([(1.0, 1.0), (4.0, z), (4.0, 2.0), (0.0, 2.0),
                            (0.0, 0.0), (4.0, 0.0), (4.0, 1.0)]))
    deck('pc16_small_angles', ''.join(
        ALL.format(n='pc16_' + n, more='') for n in (
            'wide', 'narrow', 'crack')))

    # pc17: triangles that cross or touch: two boxes through each other, one
    # that stands on the other, 1e-9 above it, and side by side with a
    # whole side in common, but vertices of its own; the block of pc16 with
    # its crack closed further than it can be; and heaps of triangles
    low = ((0., 0., 0.), (4., 4., 1.))
    put('pc17_through', boxes(low, ((1., 1., .5), (3., 2., 2.))))
    put('pc17_on', boxes(low, ((1., 1., 1.), (3., 2., 2.))))
    put('pc17_above', boxes(low, ((1., 1., 1 + 1e-9), (3., 2., 2.))))
    put('pc17_side', boxes(low, ((4., 0., 0.), (6., 4., 1.))))
    put('pc17_fold', bars([(1.0, 1.0), (4.0, 0.95), (4.0, 2.0), (0.0, 2.0),
                           (0.0, 0.0), (4.0, 0.0), (4.0, 0.98)]))
    text = ''.join(ALL.format(n='pc17_' + n, more='') for n in (
        'through', 'on', 'above', 'side', 'fold'))
    for k in range(8):
        kind = ('grid', 'plane', 'free', 'utm')[k % 4]
        put('pc17_%s%d' % (kind, k), heap(kind, k))
        text += CROSS.format(n='pc17_%s%d' % (kind, k))
    deck('pc17_crossing', text)

    # pc18: how small the cells have to be: a cube; a plate 0.04 thick
    # between two others; a block 10 wide with a crack of 2 degrees in one
    # side, also at UTM coordinates; a prism whose sides turn by 36 degrees,
    # as lines and not; a ball with a fold; a wedge so narrow that createpts stops; and two
    # where the balls are not counted: no materials, and an open surface
    z = 5 + 0.5 * math.tan(math.radians(2.0))
    block = bars([(9.5, 5.0), (10.0, z), (10.0, 10.0), (0.0, 10.0),
                  (0.0, 0.0), (10.0, 0.0), (10.0, 5.0)])
    put('pc18_cube', cube(2))
    put('pc18_plate', layers(0.0, 1.0, 1.04, 2.0))
    put('pc18_crack', block)
    put('pc18_utm', ([(p[0] + 5e5, p[1] + 3.6e6, p[2] + 1024.0)
                      for p in block[0]],) + block[1:])
    put('pc18_lines', lab(L.prism(10)))
    put('pc18_smooth', lab(L.prism(10)))
    put('pc18_fold', folded())
    put('pc18_stop', lab(([(0., 0., 0.), (3., 1., 0.), (3., 0., 2e-7),
                           (3., -1., 0.)],
                          [(0, 2, 1), (0, 1, 3), (1, 2, 3), (2, 0, 3)])))
    put('pc18_plain', cube(2)[:2])
    S = cube(2)
    put('pc18_open', tuple(x[1:] if k else x for k, x in enumerate(S)))
    deck('pc18_ball_size', ''.join(
        BALLS.format(n='pc18_' + n, h=h, more=m) for n, h, m in (
            ('cube', 0.25, ''), ('plate', 0.25, ''), ('crack', 1.0, ''),
            ('utm', 1.0, ''), ('lines', 0.5, ' / sharp_angle, 30.'),
            ('smooth', 0.5, ' / sharp_angle, 40.'), ('fold', 0.15, ''))) + ''.join(
        BALLS.replace('createpts', '* createpts').format(
            n='pc18_' + n, h=0.25, more='') for n in (
                'stop', 'plain', 'open')))

    # pc11: commands that must fail, and LaGriT goes on
    deck('pc11_errors', """read / avs / pc10.inp / plc
cmo / create / empty / / / tri
cmo / create / hex / / / hex
createpts / brick / xyz / 2 2 2 / 0. 0. 0. / 1. 1. 1. / 1 1 1
cmo / create / quad / / / quad
createpts / brick / xyz / 3 3 1 / 0. 0. 0. / 1. 1. 0. / 1 1 1
compute / plc_check
compute / plc_check / 7
compute / plc_check / nosuch
compute / plc_check / empty
compute / plc_check / hex
compute / plc_check / quad
compute / plc_check / plc / edges, ln
compute / plc_check / plc / 30.
compute / plc_check / plc / lines
compute / plc_check / plc / lines, 3
compute / plc_check / plc / lines, plc
compute / plc_check / plc / lines, x / corners, x
compute / plc_check / plc / sharp_angle
compute / plc_check / plc / sharp_angle, 0
compute / plc_check / plc / sharp_angle, 180.
compute / plc_check / plc / patch, itet
compute / plc_check / plc / patch, xic
compute / plc_check / plc / t_min
compute / plc_check / plc / t_min, 0.
compute / plc_check / plc / thin, th
compute / plc_check / plc / t_min, 0.1 / thin
compute / plc_check / plc / t_min, 0.1 / thin, plc
compute / plc_check / plc / h_ceiling
compute / plc_check / plc / h_ceiling, 0.
compute / plc_check / plc / ball_size, size
compute / plc_check / plc / h_ceiling, 1. / ball_size
compute / plc_check / plc / h_ceiling, 1. / ball_size, itetclr
compute / plc_check / plc / h_ceiling, 1. / ball_size, s / patch, s
compute / plc_check / plc / h_ceiling, 1. / sharp_angle, 60.
compute / plc_check / plc / lines, ln
""")


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
