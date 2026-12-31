"""make_plc_labels.py WORK: the decks and surfaces of test_plc_labels.

Python 3 standard library only. cases.txt says what each deck is for.
Every surface is written without labels, about half of its triangles
turned over. The right answer goes into NAME_want.inp: the same surface
with the labels that shapes() knows.
"""

import math
import os
import random
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)),
                                '..', 'test_cv_check'))
import cvlib as C  # noqa: E402

RUN = """read / avs / {n}.inp / plc
compute / plc_labels / plc
dump / avs / {n}_out.inp / plc
cmo / delete / plc
"""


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


def blocks(n, seed, heights, mats):
    """n x n x n blocks of random materials out of mats. Blocks of one material that
    share a face are one region, found with a flood fill; the empty ones
    that reach the outside are outside, the others hollows, regions too.
    Two different regions get different numbers here, so that every face
    between two regions is in the surface, and no other."""
    rnd = random.Random(seed)
    m = {(i, j, k): rnd.choice(mats) for i in range(n)
         for j in range(n) for k in range(n)}
    for i in range(-1, n + 1):
        for j in range(-1, n + 1):
            for k in range(-1, n + 1):
                m.setdefault((i, j, k), 0)
    reg, num = {}, 0
    for start in sorted(m):              # (-1, -1, -1), outside, first
        if start in reg:
            continue
        reg[start] = num
        todo = [start]
        while todo:
            a = todo.pop()
            for d in range(3):
                for s in (-1, 1):
                    b = tuple(a[e] + s * (e == d) for e in range(3))
                    if b in m and b not in reg and m[b] == m[start]:
                        reg[b] = num
                        todo.append(b)
        num += 1
    return C.voxel_surface(
        list(range(n + 1)), list(range(n + 1)), heights,
        lambda x, y, z: reg[int(x), int(y), sum(z > h for h in heights) - 1])


def join(*parts):
    """Surfaces (P, T, c0, c1) as one, the pieces separate."""
    P, T, a, b = [], [], [], []
    for p, t, c, d in parts:
        T += [tuple(v + len(P) for v in q) for q in t]
        P += p
        a += c
        b += d
    return P, T, a, b


def ball(r, o, inside, around, levels=2):
    P, T = C.icosphere(r, levels)
    return ([tuple(x + c for x, c in zip(p, o)) for p in P], T,
            [around] * len(T), [inside] * len(T))


def ring(big, small, o, flat, inside, around, n=24, m=10):
    """A torus around z (flat) or around y, at o."""
    P = []
    for i in range(n):
        a = 2 * math.pi * i / n
        for j in range(m):
            b = 2 * math.pi * j / m
            r = big + small * math.cos(b)
            p = (r * math.cos(a), r * math.sin(a), small * math.sin(b))
            if not flat:
                p = (p[0], -p[2], p[1])
            P.append(tuple(x + c for x, c in zip(p, o)))
    T = []
    for i in range(n):
        for j in range(m):
            q = [((i + d) % n) * m + (j + e) % m
                 for d, e in ((0, 0), (1, 0), (1, 1), (0, 1))]
            T += [(q[0], q[1], q[2]), (q[0], q[2], q[3])]
    return P, T, [around] * len(T), [inside] * len(T)


def box(lo, hi, inside, around=0):
    P, T, _, _ = C.voxel_surface([lo[0], hi[0]], [lo[1], hi[1]],
                                 [lo[2], hi[2]], lambda x, y, z: 1)
    return P, T, [around] * len(T), [inside] * len(T)


def main(work):
    def deck(name, text):
        with open(os.path.join(work, name + '.lgi'), 'w') as f:
            f.write(text + 'finish\n')

    def put(name, S, seed=1):
        """NAME.inp without labels and NAME_want.inp with them, the same
        triangles, about half of them turned over"""
        rnd = random.Random(seed)
        P, T, a, b = S
        T, a, b = list(T), list(a), list(b)
        for i, t in enumerate(T):
            if rnd.random() < 0.5:
                T[i] = (t[0], t[2], t[1])
                a[i], b[i] = b[i], a[i]
        C.write_surface(os.path.join(work, name + '.inp'), P, T)
        C.write_surface(os.path.join(work, name + '_want.inp'), P, T, a, b)

    put('pl01', fault())
    deck('pl01_fault', RUN.format(n='pl01'))

    text = ''
    for s in range(6):
        # three with many contacts; three of one material, mostly, with
        # islands and hollows in it
        n, mats = 6, (0, 0, 1, 2, 3, 4)
        if s > 2:
            n, mats = 8, (1,) * 40 + (0, 2, 2, 3)
        # heights that are not even: no two centers at the same height
        h = [0.0]
        rnd = random.Random(s)
        for _ in range(n):
            h.append(h[-1] + 0.7 + 0.6 * rnd.random())
        put('pl02_%d' % s, blocks(n, s, h, mats), s)
        text += RUN.format(n='pl02_%d' % s)
    deck('pl02_blocks', text)

    # three deep: a ball in a ball in a ball, and two in the same shell
    # (the order of the pieces must not matter: the smallest first, then
    # the largest)
    put('pl03_balls', join(ball(0.4, (0.35, 0, 1.55), 5, 3),
                           ball(4.0, (0, 0, 0), 1, 0),
                           ball(3.0, (0.1, 0, 0.2), 2, 1),
                           ball(0.8, (0.3, 0, 1.5), 3, 2),
                           ball(0.8, (0.3, 0, -1.5), 4, 2)))
    put('pl03_llab', join(ball(0.4, (0.35, 0, 1.55), 5, 3),
                          ball(0.8, (0.3, 0, -1.5), 4, 2),
                          ball(0.8, (0.3, 0, 1.5), 3, 2),
                          ball(3.0, (0.1, 0, 0.2), 2, 1),
                          ball(4.0, (0, 0, 0), 1, 0)))
    put('pl03_links', join(ring(2.0, 0.4, (0, 0, 0), True, 1, 3),
                           ring(2.0, 0.4, (2.0, 0, 0.1), False, 2, 3),
                           box((-4, -4, -4), (6, 4, 4), 3)))
    P, T, a, b = join(box((0, 0, 0), (1, 1, 1), 1),
                      box((1, 1, 1), (2, 2, 2), 2))
    i, j = [k for k, p in enumerate(P) if tuple(p) == (1, 1, 1)]
    T = [tuple(i if v == j else v for v in t) for t in T]
    put('pl03_vertex', (P, T, a, b))
    deck('pl03_pieces', ''.join(RUN.format(n='pl03_' + s)
                                for s in ('balls', 'llab', 'links', 'vertex')))

    put('pl04', fault((5e5, 3.6e6, 1024.0)))
    deck('pl04_utm', RUN.format(n='pl04'))

    # 2 x 2 x 2 blocks; the number by height, then x, then y
    put('pl05', C.voxel_surface(
        [0, 0.7, 1.4], [0, 0.3, 0.6], [0, 0.1, 0.2],
        lambda x, y, z: 1 + (y > 0.3) + 2 * (x > 0.7) + 4 * (z > 0.1)))
    deck('pl05_order', RUN.format(n='pl05'))

    put('pl06', fault())
    P, T, a, b = fault()
    C.write_surface(os.path.join(work, 'pl06_open.inp'), P, T[1:],
                    [7] * (len(T) - 1), [8] * (len(T) - 1))
    C.write_surface(os.path.join(work, 'pl06_wrong.inp'), P, T,
                    [5] * len(T), [6] * len(T))
    deck('pl06_attributes', """read / avs / pl06_wrong.inp / plc
cmo / addatt / plc / keep / VINT / scalar / nelements
cmo / setatt / plc / keep / 1,0,0 / 9
cmo / create / other
compute / plc_labels / plc
cmo / status / brief
dump / avs / pl06_out.inp / plc
read / avs / pl06_open.inp / hole
compute / plc_labels / hole
dump / avs / pl06_open_out.inp / hole
read / avs / pl06.inp / bare
cmo / select / other
compute / plc_labels / bare
cmo / status / brief
""")

    # pl07: what is wrong with a surface, one kind at a time
    P, T, a, b = C.voxel_surface([0, 1, 2], [0, 1, 2], [0, 1, 2],
                                 lambda x, y, z: 1)

    def bare(name, P, T):
        C.write_surface(os.path.join(work, name + '.inp'), P, T)
    bare('pl07_open', P, T[1:])
    bare('pl07_twice', P, T + [T[3]])
    u, v, w = T[4]
    mid = tuple((s + t) / 2 for s, t in zip(P[u], P[v]))
    n = len(P)
    bare('pl07_flat', P + [mid], T[:4] + T[5:] +
         [(u, n, w), (n, v, w), (u, v, n)])
    top = sorted(k for k, p in enumerate(P) if p[2] == 2)
    new = {k: n + j for j, k in enumerate(top)}
    bare('pl07_seam', P + [P[k] for k in top],
         [tuple(new[k] for k in t) if set(t) <= set(top) else t for t in T])
    put('pl07', fault())
    deck('pl07_errors', """read / avs / pl07_open.inp / m_open
read / avs / pl07_twice.inp / m_twice
read / avs / pl07_flat.inp / m_flat
read / avs / pl07_seam.inp / m_seam
read / avs / pl07.inp / plc
read / avs / pl07.inp / m_kind
cmo / addatt / m_kind / itetclr0 / VDOUBLE / scalar / nelements
cmo / create / empty / / / tri
cmo / create / hex / / / hex
createpts / brick / xyz / 2 2 2 / 0. 0. 0. / 1. 1. 1. / 1 1 1
cmo / create / quad / / / quad
createpts / brick / xyz / 3 3 1 / 0. 0. 0. / 1. 1. 0. / 1 1 1
compute / plc_labels
compute / plc_labels / 7
compute / plc_labels / nosuch
compute / plc_labels / empty
compute / plc_labels / hex
compute / plc_labels / quad
compute / plc_labels / plc / more
compute / plc_labels / m_open
compute / plc_check / m_open / lines, rim
dump / avs / pl07_rim.inp / rim
compute / plc_labels / m_twice
compute / plc_labels / m_flat
compute / plc_labels / m_seam
cmo / select / m_seam
filter / 1 0 0
rmpoint / compress
compute / plc_labels / m_seam
compute / plc_labels / m_kind
compute / plc_labels / plc
dump / avs / pl07_out.inp / plc
""")

    put('pl08', fault())
    deck('pl08_mesh', """read / avs / pl08.inp / plc
compute / plc_check / plc
compute / plc_labels / plc
dump / avs / pl08_out.inp / plc
compute / plc_check / plc
createpts / conforming_voronoi / vor / plc / h_ceiling, 0.5 / &
  imt_id_ghost, 99
connect / exact / noadd
compute / cv_check / vor / plc / exclude, 99
* region 2 becomes 7
cmo / select / plc
eltset / e0 / itetclr0 / eq / 2
cmo / setatt / plc / itetclr0 / eltset, get, e0 / 7
eltset / e1 / itetclr1 / eq / 2
cmo / setatt / plc / itetclr1 / eltset, get, e1 / 7
compute / plc_check / plc
dump / avs / pl08_seven.inp / plc
""")


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
