"""make_validity_inputs.py OUTDIR

The small meshes of test_cv_dual_validity, each breaking one rule (or, for the
last few, legal meshes that look unusual). Python 3 standard library.
Tets are given here in LaGriT's vertex order and written in AVS order
(LaGriT 1 2 3 4 = AVS 1 2 4 3), as LaGriT's dump / avs does.
"""

import math
import os
import sys


def write_avs(path, xyz, cells, kinds, clr=None, raw=False):
    """kinds: 'tri', 'tet' or another AVS name per cell. raw: write the
    vertex numbers as given (no LaGriT -> AVS reorder)."""
    clr = clr or [1] * len(cells)
    with open(path, 'w') as f:
        f.write('%d %d 0 0 0\n' % (len(xyz), len(cells)))
        for i, p in enumerate(xyz):
            f.write('%d %.17g %.17g %.17g\n' % (i + 1, p[0], p[1], p[2]))
        for k, (c, kind) in enumerate(zip(cells, kinds)):
            v = list(c)
            if kind == 'tet' and not raw:
                v = [v[0], v[1], v[3], v[2]]
            f.write('%d %d %s %s\n' % (k + 1, clr[k], kind,
                                       ' '.join(str(x + 1) for x in v)))


def det(p, q, r, s):
    a = [q[i] - p[i] for i in range(3)]
    b = [r[i] - p[i] for i in range(3)]
    c = [s[i] - p[i] for i in range(3)]
    return (a[0] * (b[1] * c[2] - b[2] * c[1])
            - a[1] * (b[0] * c[2] - b[2] * c[0])
            + a[2] * (b[0] * c[1] - b[1] * c[0]))


def positive(xyz, t):
    """The tet t, its last two vertices swapped if needed, so that
    det > 0 in LaGriT's order."""
    t = list(t)
    if det(*[xyz[v] for v in t]) < 0:
        t[2], t[3] = t[3], t[2]
    return t


def main():
    out = sys.argv[1]
    os.makedirs(out, exist_ok=True)

    def w(name, *a, **k):
        write_avs(os.path.join(out, name + '.inp'), *a, **k)

    # two tets sharing a face: the legal base for several cases
    xyz2 = [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0, 0, 1), (1, 1, 1)]
    t1 = positive(xyz2, [0, 1, 2, 3])
    t2 = positive(xyz2, [1, 2, 3, 4])

    # a unit square of 2 counterclockwise triangles
    sq = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0)]

    w('mixed', xyz2, [[0, 1, 2], t1], ['tri', 'tet'])
    w('quad', sq, [[0, 1, 2, 3]], ['quad'])
    w('missing_vertex', sq, [[0, 1, 2], [0, 2, 9]], ['tri', 'tri'])
    # second tet inverted (negative volume)
    w('inverted', xyz2, [t1, [t2[0], t2[1], t2[3], t2[2]]],
      ['tet', 'tet'])
    # four coplanar vertices
    flat = [(0, 0, 0), (1, 0, 0), (0, 1, 0), (1, 1, 0), (0, 0, 1)]
    w('flat_tet', flat, [positive(flat, [0, 1, 2, 4]), [0, 1, 3, 2]],
      ['tet', 'tet'])
    w('repeat_vertex', xyz2, [t1, [1, 2, 3, 3]], ['tet', 'tet'])
    w('flat_tri', [(0, 0, 0), (1, 0, 0), (2, 0, 0), (0, 1, 0)],
      [[0, 1, 3], [0, 1, 2]], ['tri', 'tri'])
    # one face (0,1,2) in three tets: apexes 3 (above), 4 (below) and
    # 5 (above again)
    f3 = [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0.2, 0.2, 1), (0.2, 0.2, -1),
          (0.4, 0.3, 0.5)]
    w('face_in_3_tets', f3, [positive(f3, [0, 1, 2, k]) for k in (3, 4, 5)],
      ['tet'] * 3)
    # one edge (0,1) in three triangles of one itetclr (a book)
    bk = [(0, 0, 0), (1, 0, 0), (0.5, 1, 0), (0.5, -1, 0), (0.5, 0, 1)]
    w('edge_in_3_tris', bk, [[0, 1, 2], [1, 0, 3], [0, 1, 4]],
      ['tri'] * 3)
    # a fan of 4 triangles around the center, one turned over
    fan = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0), (0.5, 0.5, 0)]
    w('flipped_tri', fan, [[0, 1, 4], [1, 2, 4], [4, 3, 2], [3, 0, 4]],
      ['tri'] * 4)
    # a Moebius strip: 12 segments, half a turn
    n, rad, wid = 12, 1.0, 0.25
    mb = []
    for k in range(n):
        th = 2 * math.pi * k / n
        for s in (wid, -wid):
            r = rad + s * math.cos(th / 2)
            mb.append((r * math.cos(th), r * math.sin(th),
                       s * math.sin(th / 2)))
    cells = []
    for k in range(n):
        tk, bk_ = 2 * k, 2 * k + 1
        if k < n - 1:
            tn, bn = 2 * k + 2, 2 * k + 3
        else:           # the twist: top meets bottom
            tn, bn = 1, 0
        cells += [[tk, bk_, bn], [tk, bn, tn]]
    w('moebius', mb, cells, ['tri'] * len(cells))

    # legal: two fractures crossing along the edge (0,1,0)-(0,0,0)...
    # fracture 1 in the plane z = 0, fracture 2 in the plane x = 0,
    # oriented the other way
    xf = [(0, 0, 0), (0, 1, 0), (-1, 0, 0), (-1, 1, 0), (1, 0, 0),
          (1, 1, 0), (0, 0, -1), (0, 1, -1), (0, 0, 1), (0, 1, 1)]
    cf = [[0, 1, 2], [2, 1, 3], [0, 4, 1], [1, 4, 5],
          [0, 6, 1], [1, 6, 7], [0, 1, 8], [8, 1, 9]]
    w('two_fractures', xf, cf, ['tri'] * 8, clr=[1, 1, 1, 1, 2, 2, 2, 2])
    # legal: all triangles clockwise
    w('clockwise', fan, [[0, 4, 1], [1, 4, 2], [2, 4, 3], [3, 4, 0]],
      ['tri'] * 4)
    # legal, with a warning: a vertex in no cell
    w('unused_vertex', xyz2 + [(5, 5, 5)], [t1, t2], ['tet', 'tet'])
    # legal: two materials sharing a face
    w('two_materials', xyz2, [t1, t2], ['tet', 'tet'], clr=[1, 2])
    # legal: vertex data written as LaGriT writes it with many
    # attributes, each vertex's values wrapped onto a second line
    with open(os.path.join(out, 'wrapped_attr.inp'), 'w') as f:
        f.write('%d 2 5 0 0\n' % len(xyz2))
        for i, p in enumerate(xyz2):
            f.write('%d %.17g %.17g %.17g\n' % (i + 1, *p))
        for k, t in enumerate((t1, t2)):
            v = [t[0], t[1], t[3], t[2]]
            f.write('%d %d tet %s\n' % (k + 1, k + 1,
                                         ' '.join(str(x + 1) for x in v)))
        f.write('00005  1  1  1  1  1\n-def-, no units\nimt1, no units\n'
                'itp1, no units\nicr1, no units\nisn1, no units\n')
        for i in range(len(xyz2)):
            f.write('%010d   0.0E+00   %d.0E+00   0.0E+00\n'
                    '  0.0E+00   0.0E+00\n' % (i + 1, 1 + i % 2))
    # legal: two_materials again, as other tools may write it: CR LF
    # line ends, tabs between fields, Fortran D exponents, blank lines
    with open(os.path.join(out, 'two_materials.inp')) as f:
        txt = f.read().split('\n')
    nn = int(txt[0].split()[0])
    odd = [txt[0], '']
    for ln in txt[1:1 + nn]:            # vertices: D exponents
        t = ln.split()
        x = ('%.16E' % float(t[1])).replace('E', 'D')
        odd.append('%s  %s %s  %s' % (t[0], x, repr(float(t[2])), t[3]))
    for ln in txt[1 + nn:]:             # cells: tabs
        odd.append('\t'.join(ln.split()))
    with open(os.path.join(out, 'odd_text.inp'), 'w', newline='') as f:
        f.write('\r\n'.join(odd))
    # fatal: two_materials as LaGriT's settets / parents leaves it,
    # the 3 vertices of the shared face marked parents (itp1 = 41);
    # cv_dual does not take parent/child chains yet (phase 6)
    with open(os.path.join(out, 'two_materials.inp')) as f:
        txt = f.read().rstrip('\n').split('\n')
    hdr = txt[0].split()
    nn = int(hdr[0])
    shared = set(t1) & set(t2)
    txt[0] = '%s %s 3 0 0' % (hdr[0], hdr[1])
    txt += ['00003  1  1  1', 'imt1, integer', 'itp1, integer',
            'isn1, integer']
    for i in range(nn):
        txt.append('%d %d %d 0' % (i + 1, 1, 41 if i in shared else 0))
    with open(os.path.join(out, 'parent.inp'), 'w') as f:
        f.write('\n'.join(txt) + '\n')
    # legal: a tet flat to round-off. Its determinant is -5.4e-20 in
    # double precision and +2.9e-20 exactly (in double-double): one of
    # the tets connect / exact made on the C2_tilt_45 seeds of the
    # conditioning suite (mirror images across two walls and a 45
    # degree plane, all near one circle). Passes as positive.
    rt = [(-0.0577424707819554, 1.4375, -0.0239177145228181),
          (-0.0577424707819554, 1.3125, 0.0239177145228181),
          (0.0239177145228181, 1.4375, -0.0577424707819554),
          (0.0577424707819554, 1.3125, -0.0239177145228181)]
    w('round_off', rt, [[0, 1, 2, 3]], ['tet'])
    # legal: a flat tet that is a tie. An octahedron (6 points on the
    # unit sphere): its square a b c d split along a-c above (apex t)
    # and along b-d below (apex q), and the flat tet a b c d between,
    # every face shared. Its 4 points lie on a circle, so every sphere
    # through them is its circumsphere: the mesh is Delaunay, the flat
    # tet adds no volume and only faces of zero area.
    oc = [(1, 0, 0), (0, 1, 0), (-1, 0, 0), (0, -1, 0), (0, 0, 1),
          (0, 0, -1)]
    a, b, c, d, t, q = range(6)
    w('flat_tie', oc, [positive(oc, [a, b, c, t]),
                       positive(oc, [a, c, d, t]),
                       positive(oc, [a, b, d, q]),
                       positive(oc, [b, c, d, q]),
                       [a, b, c, d]], ['tet'] * 5)
    print('wrote 20 meshes in', out)


if __name__ == '__main__':
    main()
