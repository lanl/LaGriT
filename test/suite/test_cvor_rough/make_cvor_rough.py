"""make_cvor_rough.py WORK: the decks and surfaces of test_cvor_rough.

Python 3 standard library only. cases.txt says what each deck is for.
"""

import math
import os
import random
import sys

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)),
                             '..', x) for x in ('test_cv_check',
                                                'test_plc_check')]
import cvlib as C  # noqa: E402
from plclib import folded  # noqa: E402

UTM = (443000.0, 3699000.0, 1700.0)

# {n} the name of the files, {p} the surface, {h} the size and options
MESH = """createpts / conforming_voronoi / vor / {p} / h_ceiling, {h} / &
  imt_id_ghost, 99
connect / exact / noadd
compute / cv_check / vor / {p} / exclude, 99
dump / avs / {n}_vor.inp / vor
"""
STOP = 'createpts / conforming_voronoi / vor / {p} / h_ceiling, 0.5\n'
READ = 'read / avs / {p}.inp / {p}\n'

UNITS = """cmo / create / st
stack / layers / avs / s0.inp, 1 / s1.inp, 2 / s2.inp, 3 / s3.inp, 3
stack / fill / pri / st
hextotet / 3 / tet / pri
extract / surfmesh / 1,0,0 / units / tet
dump / avs / units.inp / units
"""


def cone(n, o=(0.0, 0.0, 0.0)):
    """A cone with n sides: radius 1, height 2."""
    P = [(math.cos(2 * math.pi * i / n), math.sin(2 * math.pi * i / n), 0.0)
         for i in range(n)] + [(0.0, 0.0, 2.0), (0.0, 0.0, 0.0)]
    T = [(i, (i + 1) % n, n) for i in range(n)]
    T += [((i + 1) % n, i, n + 1) for i in range(n)]
    return [tuple(x + c for x, c in zip(p, o)) for p in P], T


def rough_sphere(level=3, noise=0.02, seed=1):
    """A sphere of 1,280 triangles (level 2: 320), 2% noise on its radius."""
    P, T = C.icosphere(1.0, level)
    rnd = random.Random(seed)
    out = []
    for p in P:
        s = 1 + noise * rnd.gauss(0, 1)
        out.append(tuple(s * x for x in p))
    return out, T


def sheet(path, z, noise, seed, n=12):
    """n x n squares of two triangles; noise: of the heights."""
    rnd = random.Random(seed)
    P = [(float(i), float(j), z + noise * rnd.gauss(0, 1))
         for j in range(n + 1) for i in range(n + 1)]
    T = []
    for j in range(n):
        for i in range(n):
            a = j * (n + 1) + i
            T += [(a, a + 1, a + n + 2), (a, a + n + 2, a + n + 1)]
    C.write_surface(path, P, T)


# ---- models where createpts must stop: vertices, triangles (or segments),
#      and the two materials of each

TETS = ((0, 2, 1), (0, 1, 3), (1, 2, 3), (2, 0, 3))


def solids(*parts):
    """Each part: its vertices, and its triangles by their numbers there,
    facing out. Vertices at the same place become one. Part k: material k"""
    P, T, c1 = [], [], []
    for k, (Q, t) in enumerate(parts):
        for q in Q:
            if q not in P:
                P.append(q)
        T += [tuple(P.index(Q[v]) for v in f) for f in t]
        c1 += [k + 1] * len(t)
    return P, T, [0] * len(T), c1


def box(lo, hi):
    P = [(x, y, z) for z in (lo[2], hi[2]) for y in (lo[1], hi[1])
         for x in (lo[0], hi[0])]
    T = []
    for a, b, c, d in ((0, 2, 3, 1), (4, 5, 7, 6), (0, 1, 5, 4),
                       (2, 6, 7, 3), (0, 4, 6, 2), (1, 3, 7, 5)):
        T += [(a, b, c), (a, c, d)]
    return P, T


def tet(*P):
    return list(P), TETS


def polygons(*parts):
    """2D: each part a list of vertices, counterclockwise"""
    P, S, c1 = [], [], []
    for k, q in enumerate(parts):
        n = len(P)
        P += [(x, y, 0.0) for x, y in q]
        S += [(n + i, n + (i + 1) % len(q)) for i in range(len(q))]
        c1 += [k + 1] * len(q)
    return P, S, [0] * len(S), c1


# a box with a valley of 0.06 degrees that ends 0.01 above its bottom. So
# the ball at the end of the valley is small, and just above it the sides of
# the valley are only 5e-6 apart
SPIKE = [(0., 4.99), (41., 4.99), (41., 15.), (26.6952, 15.), (26.69, 5.),
         (26.6848, 15.), (0., 15.)]
low = box((0., 0., 0.), (4., 4., 1.))
# what the message must say: 'touch' without a common vertex, 'cross' with
# one or two, or 'narrow'
STOPS = {
    'cr05': [
        ('face', 'touch', solids(low, box((1., 1., 1.), (3., 2., 2.)))),
        ('tip', 'touch', solids(low, tet(
            (1., 1., 2.), (1.5, 2.5, 2.), (2.5, 1., 2.), (1.25, 2.5, 1.)))),
        ('through', 'touch', solids(low, box((1., 1., .5), (3., 2., 2.)))),
        ('flat', 'cross', solids(
            tet((0., 0., 0.), (0., 3., 0.), (3., 0., 0.), (0., 0., -1.)),
            tet((0., 0., 0.), (3., 0., 0.), (1., 2.5, 0.), (0., 0., 1.)))),
        ('near', 'narrow', solids(low, box((1., 1., 1 + 1e-9),
                                           (3., 2., 2.)))),
        ('wedge', 'narrow', solids(tet(
            (0., 0., 0.), (3., 1., 0.), (3., 0., 2e-7), (3., -1., 0.))))],
    'cr06': [
        ('side', 'touch', polygons([(0., 0.), (4., 0.), (4., 1.), (0., 1.)],
                                   [(1., 1.), (2., 1.), (2., 2.), (1., 2.)])),
        ('over', 'touch', polygons([(0., 0.), (4., 0.), (4., 1.), (0., 1.)],
                                   [(1., .5), (2., .5), (2., 2.), (1., 2.)])),
        ('close', 'narrow', polygons(
            [(0., 0.), (4., 0.), (4., 1.), (0., 1.)],
            [(1., 1 + 1e-8), (2., 1 + 1e-8), (2., 2.), (1., 2.)])),
        ('spike', 'narrow', polygons(SPIKE))]}


# cr09: what crosses there, and goes on with h_floor
CROSS3 = STOPS['cr05'][2][2]
CROSS2 = STOPS['cr06'][1][2]


def write_lines(path, S):
    """A 2D model"""
    P, L, c0, c1 = S
    with open(path, 'w') as f:
        f.write('%d %d 0 2 0\n' % (len(P), len(L)))
        for i, p in enumerate(P):
            f.write('%d %r %r %r\n' % ((i + 1,) + p))
        for i, (a, b) in enumerate(L):
            f.write('%d 1 line %d %d\n' % (i + 1, a + 1, b + 1))
        f.write('2 1 1\nitetclr0, integer\nitetclr1, integer\n')
        for i, (a, b) in enumerate(zip(c0, c1)):
            f.write('%d %d %d\n' % (i + 1, a, b))


def main(work):
    def put(name, S):
        """one material, triangles that face out"""
        P, T = S
        C.write_surface(os.path.join(work, name + '.inp'), P, T,
                        [0] * len(T), [1] * len(T))

    def deck(name, text):
        with open(os.path.join(work, name + '.lgi'), 'w') as f:
            f.write(text + 'finish\n')

    put('cone14', cone(14))
    put('cone100', cone(100))
    put('cone_utm', cone(100, UTM))
    put('sphere', rough_sphere())
    put('coarse', rough_sphere(2, 0.03, 2))
    for k in range(4):
        sheet(os.path.join(work, 's%d.inp' % k), 3.0 * k, 0.4 * (k > 0), k)
    deck('cr01_cone14', READ.format(p='cone14') +
         MESH.format(n='cone14', p='cone14', h='0.3'))
    deck('cr02_cone100', READ.format(p='cone100') + READ.format(p='cone_utm') +
         MESH.format(n='cone100', p='cone100', h='0.3') +
         MESH.format(n='cone100b', p='cone100', h='0.3 / seed, 2') +
         MESH.format(n='cone_utm', p='cone_utm', h='0.3'))
    deck('cr03_sphere', READ.format(p='sphere') +
         MESH.format(n='sphere', p='sphere', h='0.2 / sharp_angle, 50'))
    deck('cr04_units', UNITS +
         MESH.format(n='units', p='units', h='1. / sharp_angle, 50'))
    for name, models in (('cr05_stops', STOPS['cr05']),
                         ('cr06_stops_2d', STOPS['cr06'])):
        text = ''
        for n, _, S in models:
            if len(S[1][0]) == 3:
                C.write_surface(os.path.join(work, n + '.inp'), *S)
            else:
                write_lines(os.path.join(work, n + '.inp'), S)
            text += READ.format(p=n) + STOP.format(p=n)
        deck(name, text)
    deck('cr07_holes', READ.format(p='coarse') + READ.format(p='sphere') +
         MESH.format(n='coarse', p='coarse', h='0.25 / seed, 15') +
         MESH.format(n='finer', p='sphere', h='0.25 / seed, 4'))
    # the coarse sphere, and beside it a body 3e-4 wide, material 2
    P, T = rough_sphere(2, 0.03, 2)
    n, e = len(P), 3e-4
    P += [(1.5, 0.0, 0.0), (1.5 + e, 0.0, 0.0), (1.5, e, 0.0), (1.5, 0.0, e)]
    T = T + [(n, n + 2, n + 1), (n, n + 1, n + 3), (n + 1, n + 2, n + 3),
             (n + 2, n, n + 3)]
    C.write_surface(os.path.join(work, 'tiny.inp'), P, T, [0] * len(T),
                    [1] * (len(T) - 4) + [2] * 4)
    deck('cr08_tiny', READ.format(p='tiny') +
         MESH.format(n='tiny', p='tiny', h='0.25 / seed, 3'))
    # h_floor: a ball with a fold, without and with it; two boxes and two
    # rectangles that cross
    put('fold', folded()[:2])
    text = READ.format(p='fold') + \
        MESH.format(n='fold', p='fold', h='0.15') + \
        MESH.format(n='floor', p='fold', h='0.15 / h_floor, 0.03')
    for n, S, h in (('box2', CROSS3, '0.5 / h_floor, 0.1'),
                    ('flat2', CROSS2, '0.5 / h_floor, 0.05')):
        path = os.path.join(work, n + '.inp')
        if len(S[1][0]) == 3:
            C.write_surface(path, *S)
        else:
            write_lines(path, S)
        text += READ.format(p=n) + \
            STOP.format(p=n).replace('h_ceiling, 0.5', 'h_ceiling, ' + h)
    deck('cr09_floor', text)


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
