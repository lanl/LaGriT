"""make_cv_check.py WORK: the decks and input meshes of test_cv_check.

Python 3 standard library only. See 00README for what each deck is for.
"""

import math
import os
import random
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cvlib as C  # noqa: E402

# the vertices connected as one material, then their own materials back,
# so that connect adds nothing at the interfaces
CONNECT = """read / avs / {pts} / {mo}
cmo / addatt / {mo} / keep / VINT / scalar / nnodes
cmo / copyatt / {mo} {mo} / keep imt1
cmo / setatt / {mo} / imt / 1 0 0 / 1
cmo / setatt / {mo} / itp / 1 0 0 / 0
connect / exact
cmo / copyatt / {mo} {mo} / imt1 keep
cmo / DELATT / {mo} / keep
"""
# what the checker works from: the dual faces and volumes, and the
# medial balls of the surface
FILES = """dump / control_volume / {mo} / paraview, {root} &
  / paraview_faces, on / vtu_format, ascii{ghost}
cmo / copy / ps / {plc}
compute / medial_axis / pa / ps / both / 60. / {rmax:.15g}
dump / avs / {root}_ma.inp / ps
"""


def grid(n, h=1.0, o=(0.0, 0.0, 0.0)):
    return [(o[0] + h * i, o[1] + h * j, o[2] + h * k)
            for k in range(n[2]) for j in range(n[1]) for i in range(n[0])]


def fault():
    """Blocks: a fault at x = 2 lifts the interface from z = 1 to 1.25,
    and a block of material 3 lies 0.25 under the top."""
    xs = [0, 0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4]
    ys = [0, 0.5, 1, 1.5, 2, 2.5, 3]
    zs = [0, 0.5, 1, 1.25, 1.75, 2.25, 2.75, 3]

    def mat(x, y, z):
        if 2.5 < x < 3.5 and 1 < y < 2 and 1.75 < z < 2.75:
            return 3
        return 1 if z < (1 if x < 2 else 1.25) else 2
    return xs, ys, zs, mat


def main(work):
    def deck(name, text):
        with open(os.path.join(work, name + '.lgi'), 'w') as f:
            f.write(text + 'finish\n')

    def w(name):
        return os.path.join(work, name)

    # cc01: flat layers, the surface moved off the interfaces by s
    P = grid((6, 6, 6))
    C.write_points(w('cc01.pts'), P, [2 if 1.5 < p[2] < 3.5 else 1
                                      for p in P])
    t = CONNECT.format(pts='cc01.pts', mo='mo')
    for s in (3, 7, 20):
        V, T, a, b = [], [], [], []
        for z, up in ((1.5 + s / 100, 0), (3.5 + s / 100, 1)):
            o, n = len(V), 21
            V += [(i - 7.5, j - 7.5, z) for j in range(n) for i in range(n)]
            for j in range(n - 1):
                for i in range(n - 1):
                    q = o + j * n + i
                    T += [(q, q + 1, q + n + 1), (q, q + n + 1, q + n)]
                    a += [1, 1] if up else [2, 2]
                    b += [2, 2] if up else [1, 1]
        C.write_surface(w('cc01_%d.inp' % s), V, T, a, b)
        t += ('read / avs / cc01_%d.inp / plc\ncompute / cv_check / mo / plc'
              ' / bad_faces, bad%d\ndump / avs / cc01_bad%d.inp / bad%d\n'
              'cmo / delete / plc\n'
              % (s, s, s, s))
    deck('cc01_layers', t)

    # cc02: the same layers in a closed box
    S = C.voxel_surface(list(range(6)), list(range(6)),
                        [0, 0.5, 1.5, 2.5, 3.5, 4.5, 5],
                        lambda x, y, z: 2 if 1.5 < z < 3.5 else 1)
    C.write_surface(w('cc02.inp'), *S)
    deck('cc02_box', CONNECT.format(pts='cc01.pts', mo='mo') +
         'read / avs / cc02.inp / plc\ncompute / cv_check / mo / plc'
         ' / bad_faces, bad, 0\ndump / avs / cc02_bad.inp / bad\n')

    # cc03: a cube of cells with ghosts around it: 5 above, 4 elsewhere
    P = grid((8, 8, 8))
    C.write_points(w('cc03.pts'), P, [
        1 if all(0 < c < 7 for c in p) else 5 if p[2] == 7 else 4
        for p in P])
    e = [0.5 + i for i in range(7)]
    S = C.voxel_surface(e, e, e, lambda x, y, z: 1)
    C.write_surface(w('cc03.inp'), *S)
    deck('cc03_ghosts', CONNECT.format(pts='cc03.pts', mo='mo') +
         'read / avs / cc03.inp / plc\n'
         'compute / cv_check / mo / plc / exclude, 4, 5\n'
         'compute / cv_check / mo / plc\n')

    # cc04: a sphere from mirrored seeds, 0.12 in and out
    P, m, n = [], [], 220
    for i in range(n):
        z = 1 - (2 * i + 1) / n
        r, f = math.sqrt(1 - z * z), i * math.pi * (3 - math.sqrt(5))
        for d, k in ((0.88, 1), (1.12, 4)):
            P.append((d * r * math.cos(f), d * r * math.sin(f), d * z))
            m.append(k)
    rnd = random.Random(4)
    while len(P) < 2 * n + 150:
        p = tuple(rnd.uniform(-0.75, 0.75) for _ in range(3))
        if math.dist(p, (0, 0, 0)) < 0.72 and min(
                math.dist(p, q) for q in P) > 0.15:
            P.append(p)
            m.append(1)
    C.write_points(w('cc04.pts'), P, m)
    V, T = C.icosphere(1.0, 3)
    C.write_surface(w('cc04.inp'), V, T, [0] * len(T), [1] * len(T))
    deck('cc04_sphere', CONNECT.format(pts='cc04.pts', mo='mo') +
         'read / avs / cc04.inp / plc\n'
         'compute / cv_check / mo / plc / exclude, 4 / bad_faces, bad, 0\n'
         'dump / avs / cc04_bad.inp / bad\n' +
         FILES.format(mo='mo', root='cc04', plc='plc', ghost=' / exclude, 4',
                      rmax=C.REACH * C.mean_edge(V, T)))

    # cc05, cc06: a fault and a block, vertices jittered; at the origin
    # and at UTM coordinates
    xs, ys, zs, mat = fault()
    rnd = random.Random(5)
    P = []
    for p in grid((9, 7, 7), 0.5):
        q = [c if c in (0.0, hi) else c + rnd.uniform(-0.12, 0.12)
             for c, hi in zip(p, (4.0, 3.0, 3.0))]
        P.append(tuple(q))
    m = [mat(*p) for p in P]
    for name, o in (('cc05', (0, 0, 0)), ('cc06', (5e5, 3.6e6, 1024))):
        C.write_points(w(name + '.pts'), [tuple(a + b for a, b in zip(p, o))
                                          for p in P], m)
        S = C.voxel_surface([x + o[0] for x in xs], [y + o[1] for y in ys],
                            [z + o[2] for z in zs],
                            lambda x, y, z: mat(x - o[0], y - o[1],
                                                z - o[2]))
        C.write_surface(w(name + '.inp'), *S)
        t = CONNECT.format(pts=name + '.pts', mo='mo')
        t += ('read / avs / %s.inp / plc\n'
              'compute / cv_check / mo / plc / bad_faces, bad, 0.\n'
              'dump / avs / %s_bad.inp / bad\n' % (name, name))
        if name == 'cc05':
            t += FILES.format(mo='mo', root=name, plc='plc', ghost='',
                              rmax=C.REACH * C.mean_edge(S[0], S[1]))
            S5 = S
        deck({'cc05': 'cc05_fault', 'cc06': 'cc06_utm'}[name], t)

    # cc07: the same surface, half its triangles turned over with their
    # two materials swapped; and with no materials at all
    V, T, a, b = S5
    T7, a7, b7 = [], [], []
    for q, x, y in zip(T, a, b):
        if rnd.random() < 0.5:
            q, x, y = (q[0], q[2], q[1]), y, x
        T7.append(q)
        a7.append(x)
        b7.append(y)
    # and a vertex on no triangle, in the middle of the interface
    V7 = V + [(1.02, 1.03, 1.01)]
    C.write_surface(w('cc07_turned.inp'), V7, T7, a7, b7)
    C.write_surface(w('cc07_nolabels.inp'), V, T)
    t = CONNECT.format(pts='cc05.pts', mo='mo')
    for s in ('cc05', 'cc07_turned', 'cc07_nolabels'):
        t += ('read / avs / %s.inp / plc\ncompute / cv_check / mo / plc\n'
              'cmo / delete / plc\n'
              % s)
    deck('cc07_turned', t)

    # cc08: the options in any order; mo_bad replaced; nothing else
    # changed, and the current mesh object still current
    deck('cc08_options', CONNECT.format(pts='cc05.pts', mo='mo') +
         """read / avs / cc05.inp / plc
dump / avs / cc08_mo_before.inp / mo
dump / avs / cc08_plc_before.inp / plc
cmo / create / other
compute / cv_check / mo / plc / bad_faces, bad, 0.1 / exclude, 3
cmo / status / brief
dump / avs / cc08_bad1.inp / bad
compute / cv_check / mo / plc / exclude, 3 / bad_faces, bad, 0.1
dump / avs / cc08_bad2.inp / bad
compute / cv_check / mo / plc / exclude, 3 / bad_faces, bad
dump / avs / cc08_bad3.inp / bad
compute / cv_check / mo / plc / bad_faces, bad, 10 / exclude, 3
cmo / status / bad / brief
cmo / select / other
compute / cv_check / mo / plc
cmo / status / brief
dump / avs / cc08_mo_after.inp / mo
dump / avs / cc08_plc_after.inp / plc
""")

    # cc10: a slanted spike (material 2, excluded) with its tip 0.3
    # above a flat sheet, in coarse triangles. The spike points along
    # the sheet more than at it, so no medial ball is kept at the tip,
    # and the distance to the sheet decides there. Outward normals.
    V = [(0.6, 2, 0.8), (3.5, 1.15, 1.25), (3.5, 2.85, 1.25),
         (3.5, 2.85, 2.95), (3.5, 1.15, 2.95)]
    T = [(0, 2, 1), (0, 3, 2), (0, 4, 3), (0, 1, 4), (1, 2, 3), (1, 3, 4)]
    a, b = [1] * 6, [2] * 6
    n = 5
    V += [(i, j, 0.5) for j in range(n) for i in range(n)]
    for j in range(n - 1):
        for i in range(n - 1):
            q = 5 + j * n + i
            T += [(q, q + 1, q + n + 1), (q, q + n + 1, q + n)]
            a += [1, 1]
            b += [3, 3]
    C.write_surface(w('cc10.inp'), V, T, a, b)
    rnd = random.Random(10)
    P, m = [], []
    for p in grid((9, 9, 7), 0.5):
        q = [c if c in (0.0, hi) else c + rnd.uniform(-0.15, 0.15)
             for c, hi in zip(p, (4.0, 4.0, 3.0))]
        t = (q[0] - 0.6) / 2.9            # 0 at the tip, 1 at the base
        P.append(tuple(q))
        m.append(3 if q[2] < 0.5 else 2 if 0 < t < 1 and
                 max(abs(q[1] - 2), abs(q[2] - 0.8 - 1.3 * t)) < 0.85 * t
                 else 1)
    C.write_points(w('cc10.pts'), P, m)
    deck('cc10_tip', CONNECT.format(pts='cc10.pts', mo='mo') +
         'read / avs / cc10.inp / plc\n'
         'compute / cv_check / mo / plc / exclude, 2 / bad_faces, bad, 0\n'
         'dump / avs / cc10_bad.inp / bad\n' +
         FILES.format(mo='mo', root='cc10', plc='plc',
                      ghost=' / exclude, 2 / exclude_force',
                      rmax=C.REACH * C.mean_edge(V, T)))

    # cc09: commands that must fail, and LaGriT goes on
    deck('cc09_errors', CONNECT.format(pts='cc01.pts', mo='mo') +
         """read / avs / cc02.inp / plc
cmo / create / empty / / / tri
compute / cv_check
compute / cv_check / mo
compute / cv_check / nosuch / plc
compute / cv_check / mo / nosuch
compute / cv_check / plc / plc
compute / cv_check / mo / mo
compute / cv_check / mo / empty
compute / cv_check / mo / plc / excluded, 2
compute / cv_check / mo / plc / exclude
compute / cv_check / mo / plc / exclude, two
compute / cv_check / mo / plc / 2
compute / cv_check / mo / plc / bad_faces
compute / cv_check / mo / plc / bad_faces, 0.1
compute / cv_check / mo / plc / bad_faces, plc
compute / cv_check / mo / plc / bad_faces, bad, -1.
compute / cv_check / mo / plc
""")


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
