"""make_cvor_rough.py WORK: the decks and surfaces of test_cvor_rough.

Python 3 standard library only. cases.txt says what each deck is for.
"""

import math
import os
import random
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)),
                                '..', 'test_cv_check'))
import cvlib as C  # noqa: E402

UTM = (443000.0, 3699000.0, 1700.0)

# {n} the name of the files, {p} the surface, {h} the size and options
MESH = """createpts / conforming_voronoi / vor / {p} / h_ceiling, {h} / &
  imt_id_ghost, 99
connect / exact / noadd
compute / cv_check / vor / {p} / exclude, 99
dump / avs / {n}_vor.inp / vor
"""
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


def rough_sphere():
    """A sphere of 1,280 triangles, 2% noise on its radius."""
    P, T = C.icosphere(1.0, 3)
    rnd = random.Random(1)
    out = []
    for p in P:
        s = 1 + 0.02 * rnd.gauss(0, 1)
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


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
