"""make_short_reports.py WORK: writes the decks of test_short_reports.

Python 3 standard library only. Every model is a box of tets with flat
layers, made with createpts / brick, so nothing is read from a file but
the sphere of sr06.
"""
import math
import os
import sys

WORK = sys.argv[1]


def layers(z, nx=8):
    """A box 2 x 2 x 2 with layers between the heights z: tets that
    follow the layers, in mo_t; the surfaces in mo_plc."""
    # addmesh / append adds the numbers up: 1, 2, 3, ...
    mats = [1] * len(z)
    t = ['cmo / create / mo_h / / / hex']
    for k in range(len(z) - 1):
        t += ['cmo / create / mo_%d / / / hex' % k,
              'createpts / brick / xyz / %d %d 2 / 0. 0. %r / 2. 2. %r / 1 1 1'
              % (nx + 1, nx + 1, z[k], z[k + 1]),
              'cmo / setatt / mo_%d / imt / 1,0,0 / %d' % (k, mats[k]),
              'cmo / setatt / mo_%d / itetclr / 1,0,0 / %d' % (k, mats[k]),
              'addmesh / append / mo_h / mo_h / mo_%d' % k if k else
              'cmo / copy / mo_h / mo_0']
    return t + ['cmo / select / mo_h', 'filter / 1,0,0', 'rmpoint / compress',
                'hextotet / 6 / mo_t / mo_h', 'resetpts / itp',
                'extract / surfmesh / 1,0,0 / mo_plc / mo_t']


def cells(h, more=''):
    """The conforming Voronoi mesh mo_v with ghosts 99."""
    return ['createpts / conforming_voronoi / mo_v / mo_plc / h_ceiling, %r%s'
            ' / imt_id_ghost, 99' % (h, more), 'connect / exact / noadd']


def points(z, nz):
    """A mesh mo_v that knows nothing of the layers: a lattice of
    vertices, each with the material of its height."""
    t = ['cmo / create / mo_v / / / tet',
         'createpts / xyz / 9 9 %d / 0. 0. 0. / 2. 2. 2. / 1 1 1' % nz,
         'cmo / setatt / mo_v / imt / 1,0,0 / 1']
    for k in range(1, len(z) - 1):
        t += ['pset / p%d / attribute / zic / 1,0,0 / %r / gt' % (k, z[k]),
              'cmo / setatt / mo_v / imt / pset, get, p%d / %d' % (k, k + 1)]
    return t + ['connect / exact / noadd']


def sphere(name, r, n):
    """An octahedron split n times along each edge, on a sphere of
    radius r: the surface of material 1, outside 0."""
    V, T, num = [], [], {}

    def v(p):
        q = math.sqrt(sum(x * x for x in p))
        k = tuple(round(x / q, 12) for x in p)
        if k not in num:
            num[k] = len(V) + 1
            V.append([r * x / q for x in p])
        return num[k]
    for sx in (1, -1):
        for sy in (1, -1):
            for sz in (1, -1):
                def at(i, j):
                    return v((sx * i, sy * j, sz * (n - i - j)))
                for i in range(n):
                    for j in range(n - i):
                        f = [(at(i, j), at(i + 1, j), at(i, j + 1))]
                        if i + j < n - 1:
                            f.append((at(i + 1, j), at(i + 1, j + 1),
                                      at(i, j + 1)))
                        T += f if sx * sy * sz > 0 else [g[::-1] for g in f]
    with open(os.path.join(WORK, name), 'w') as o:
        o.write('%d %d 1 2 0\n' % (len(V), len(T)))
        for i, p in enumerate(V):
            o.write('%d %.17g %.17g %.17g\n' % (i + 1, *p))
        for i, t in enumerate(T):
            o.write('%d 1 tri %d %d %d\n' % ((i + 1,) + t))
        o.write('1 1\nimt1, integer\n')
        for i in range(len(V)):
            o.write('%d 1\n' % (i + 1))
        o.write('2 1 1\nitetclr0, integer\nitetclr1, integer\n')
        for i in range(len(T)):
            o.write('%d 0 1\n' % (i + 1))


def spike(name, deg):
    """A box 4 x 3 with a spike of material 1 in material 2: height 2,
    deg degrees at its tip."""
    w = 2 * math.tan(math.radians(deg / 2))
    p = [(0, 0), (4, 0), (4, 3), (0, 3), (2 - w, .5), (2 + w, .5), (2, 2.5)]
    # (vertex, vertex, material on the right, on the left)
    s = [(0, 1, 0, 2), (1, 2, 0, 2), (2, 3, 0, 2), (3, 0, 0, 2),
         (4, 5, 2, 1), (5, 6, 2, 1), (6, 4, 2, 1)]
    with open(os.path.join(WORK, name), 'w') as o:
        o.write('%d %d 1 2 0\n' % (len(p), len(s)))
        for i, q in enumerate(p):
            o.write('%d %.17g %.17g 0\n' % ((i + 1,) + q))
        for i, (a, b, _r, k) in enumerate(s):
            o.write('%d %d line %d %d\n' % (i + 1, k, a + 1, b + 1))
        o.write('1 1\nimt1, integer\n')
        for i in range(len(p)):
            o.write('%d 1\n' % (i + 1))
        o.write('2 1 1\nitetclr0, integer\nitetclr1, integer\n')
        for i, (_a, _b, r, k) in enumerate(s):
            o.write('%d %d %d\n' % (i + 1, r, k))


def twice(name):
    """12 x 12 vertices, not on a lattice, and 60 of them once more."""
    p = [(i + .3 * math.sin(3 * i + 7 * j), j + .3 * math.sin(5 * i + 2 * j))
         for i in range(12) for j in range(12)]
    p += p[40:100]
    with open(os.path.join(WORK, name), 'w') as o:
        o.write('%d 0 0 0 0\n' % len(p))
        for i, q in enumerate(p):
            o.write('%d %.17g %.17g 0\n' % ((i + 1,) + q))


CHECK = 'compute / cv_check / mo_v / mo_plc'


def good(n):
    """The four reports; the files' names begin with n."""
    return [CHECK + ' / exclude, 99',
            'dump / fehm / %sf / mo_v / exclude, 99 / paraview, %sview'
            % (n, n), 'dump / stor / %ss / mo_v / exclude, 99' % n,
            'dump / control_volume / mo_v / stor, %sc.stor / exclude, 99' % n]


TWO = [0.0, 0.75, 2.0]
THIN = [0.0, 0.95, 1.05, 2.0]
D = {
    # all is good: the short reports and nothing else
    'sr01_good': layers(TWO) + cells(0.3) + good('a'),
    # the same with every detail, then off again
    'sr02_verbose': layers(TWO) + cells(0.3) + ['mode / verbose / on'] + good('b')
    + ['mode / verbose / off', CHECK + ' / exclude, 99'],
    # the ghosts not left out; a material that is not there
    'sr03_ghosts': layers(TWO) + cells(0.3)
    + [CHECK, 'dump / stor / xs1 / mo_v', CHECK + ' / exclude, 23',
       'dump / stor / s2 / mo_v / exclude, 23'],
    # a mesh without ghosts: cells reach out of it
    'sr04_no_ghosts': [
        'cmo / create / mo_v / / / tet',
        'createpts / xyz / 5 5 5 / 0. 0. 0. / 2. 2. 2. / 1 1 1',
        'perturb / 1,0,0 / 0.1 0.1 0.1',
        'cmo / setatt / mo_v / imt / 1,0,0 / 1', 'connect / exact / noadd',
        'dump / stor / ys1 / mo_v', 'dump / stor / ys2 / mo_v / hybrid'],
    # cells larger than a thin layer; then as suggested
    'sr05_thin': layers(THIN) + points(THIN, 5) + [CHECK]
    + cells(0.3, ' / cells_across, 2 / t_min, 0.05') + [CHECK + ' / exclude, 99'],
    # a round surface and large cells; then smaller cells as suggested
    'sr06_round': ['read / avs / sphere.inp / mo_plc']
    + cells(0.6, ' / seed, 6') + [CHECK + ' / exclude, 99']
    + cells(0.1) + [CHECK + ' / exclude, 99'],
    # not Delaunay: refused, with every detail; mode's own errors
    'sr07_errors': layers(TWO) + cells(0.3)
    + ['perturb / 1,0,0 / 0.0005 0.0005 0.0005', 'dump / stor / zs1 / mo_v',
       CHECK, 'connect / exact / noadd', 'dump / stor / zs2 / mo_v / exclude, 99',
       'mode / verbose / maybe', 'mode / verbose'],
    # triangles
    'sr08_2d': ['cmo / create / mo_v / / / triplane',
                'createpts / xyz / 9 9 1 / 0. 0. 0. / 2. 2. 0. / 1 1 0',
                'cmo / setatt / mo_v / imt / 1,0,0 / 1', 'connect / noadd',
                'dump / fehm / hf / mo_v / paraview, hview'],
    # every step of the way, from a model with a thin layer
    'sr09_steps': layers(THIN)
    + ['condition / thin_units / mo_c / mo_t / t_min, 0.2',
       'compute / plc_check / mo_plc / t_min, 0.2',
       'extract / surfmesh / 1,0,0 / mo_plc / mo_c',
       'compute / plc_check / mo_plc / t_min, 0.2']
    + cells(0.3) + [CHECK + ' / exclude, 99'],
    # vertices at the same place as another: connect leaves them out. And
    # a very narrow model, where it has to connect all of them
    'sr10_left_out': ['cmo / create / mo_2 / / / triplane',
                      'read / avs / twice.inp / mo_2',
                      'cmo / setatt / mo_2 / imt / 1,0,0 / 1',
                      'connect / noadd', 'dump / stor / xs / mo_2',
                      'read / avs / spike.inp / mo_plc',
                      'createpts / conforming_voronoi / mo_v / mo_plc / '
                      'h_ceiling, 0.3 / imt_id_ghost, 99', 'connect / noadd',
                      'dump / stor / xt / mo_v / exclude, 99'],
}
spike('spike.inp', 0.05)
twice('twice.inp')
sphere('sphere.inp', 1.0, 5)
for name, t in D.items():
    with open(os.path.join(WORK, name + '.lgi'), 'w') as o:
        o.write('\n'.join(t + ['finish', '']))
