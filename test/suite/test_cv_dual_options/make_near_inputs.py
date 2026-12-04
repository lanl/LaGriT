"""make_near_inputs.py MESH_3D.inp OUTDIR

Writes two meshes made from mesh_3D.inp for the local zero-area test
and the compress test (Dec 2026):

OUTDIR/near_3D.inp   mesh_3D with every coordinate moved by up to
                     1e-6 (its edges are 15625 to 1e6 long), the same
                     cells. Its 120 zero-area faces (co-spherical
                     vertices) now compute to 1e-12 to 2e-10 of d^2,
                     about half of them negative: what the seeds of a
                     conforming Voronoi mesh give, computed in floating
                     point. The moves come from Python's random with a
                     fixed seed, so the file is the same everywhere.
OUTDIR/two_scale.inp mesh_3D twice in one file, not touching: as it is,
                     moved by 3e6 in x, and shrunk by 1e-14 at the
                     origin. Its A/d values run from about 1e-9 to 1e5,
                     so values of the small copy differ by less than
                     1e-14 of the largest one.

Python 3 standard library."""
import os
import random
import sys


def read(src):
    lines = open(src).read().split('\n')
    nn, nc = (int(x) for x in lines[0].split()[:2])
    return lines, nn, nc


def main():
    src, out = sys.argv[1], sys.argv[2]
    lines, nn, nc = read(src)
    vert = lines[1:nn + 1]
    cells = lines[1 + nn:1 + nn + nc]
    rest = lines[1 + nn + nc:]

    rnd = random.Random(7)
    near = []
    for ln in vert:
        t = ln.split()
        xyz = [float(v) + 1e-6 * rnd.uniform(-1.0, 1.0) for v in t[1:4]]
        near.append('%s  %.17e  %.17e  %.17e' % (t[0], xyz[0], xyz[1],
                                                xyz[2]))
    with open(os.path.join(out, 'near_3D.inp'), 'w') as f:
        f.write('\n'.join([lines[0]] + near + cells + rest))

    # two copies: vertices 1..nn moved by 3e6 in x, nn+1..2nn shrunk
    head = lines[0].split()
    head[0], head[1] = str(2 * nn), str(2 * nc)
    big, small = [], []
    for ln in vert:
        t = ln.split()
        x, y, z = (float(v) for v in t[1:4])
        big.append('%d  %.17e  %.17e  %.17e' % (int(t[0]), x + 3e6, y, z))
        small.append('%d  %.17e  %.17e  %.17e' % (int(t[0]) + nn,
                                                 x * 1e-14, y * 1e-14,
                                                 z * 1e-14))
    cell2 = []
    for ln in cells:
        t = ln.split()
        cell2.append(' '.join([str(int(t[0]) + nc)] + t[1:3] +
                              [str(int(v) + nn) for v in t[3:]]))
    nhead = rest[0]
    nnames = int(nhead.split()[0])
    names = rest[1:1 + nnames]
    data = rest[1 + nnames:1 + nnames + nn]
    tail = rest[1 + nnames + nn:]
    data2 = []
    for ln in data:
        t = ln.split()
        data2.append('  '.join([str(int(t[0]) + nn)] + t[1:]))
    with open(os.path.join(out, 'two_scale.inp'), 'w') as f:
        f.write('\n'.join([' '.join(head)] + big + small + cells + cell2 +
                          [nhead] + names + data + data2 + tail))


if __name__ == '__main__':
    main()
