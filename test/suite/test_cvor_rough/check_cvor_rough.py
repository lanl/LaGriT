"""check_cvor_rough.py WORK LOGS: checks test_cvor_rough's runs.

Python 3 standard library only. That there is a mesh at all is the point of
this suite. Then: what cv_check says must hold; the volumes that it
compares with are computed here from the triangles; and the vertices with a
material must be inside it, the ghosts outside (some hundred of them, with
the solid angle of the surface around it). Writes summary.html
(../cv_dual_tools).
"""

import math
import os
import random
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', 'test_cv_check'))
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import cvlib as C  # noqa: E402
from pagekit import read_cases, write_case_page  # noqa: E402

# case: for each mesh its name, its surface, how many cells about, how far a
# volume may be off, and how many of the faces may be more than 10% off
CASES = {
    'cr01': [('cone14', 'cone14', 550, 0.001, 0.001)],
    'cr02': [('cone100', 'cone100', 2350, 0.015, 0.003),
             ('cone100b', 'cone100', 2350, 0.015, 0.003),
             ('cone_utm', 'cone_utm', 2350, 0.015, 0.003)],
    'cr03': [('sphere', 'sphere', 15600, 0.002, 0.06)],
    'cr04': [('units', 'units', 41200, 0.001, 0.005)]}


class Checks:
    def __init__(self):
        self.rows = []

    def __call__(self, what, value, ok):
        self.rows.append((what, str(value), 'PASS' if ok else 'FAIL'))


def solid_angle(p, a, b, c):
    """of the triangle a b c seen from p, positive if it faces away"""
    a, b, c = C.sub(a, p), C.sub(b, p), C.sub(c, p)
    x, y, z = (math.sqrt(C.dot(v, v)) for v in (a, b, c))
    return 2 * math.atan2(C.dot(a, C.cross(b, c)), x * y * z +
                          C.dot(a, b) * z + C.dot(b, c) * x +
                          C.dot(c, a) * y)


def inside(p, S):
    """the material at p, 0 outside: the triangles around it fill 4 pi"""
    P, T, c0, c1 = S
    w = {}
    for t, a, b in zip(T, c0, c1):
        s = solid_angle(p, *(P[v] for v in t))
        w[b] = w.get(b, 0.0) + s
        w[a] = w.get(a, 0.0) - s
    m = [k for k, s in w.items() if k and s > 2 * math.pi]
    return m[0] if len(m) == 1 else (0 if not m else -1)


def mesh(ck, work, rep, name, plc, cells, voff, foff):
    """One mesh. rep: createpts' report and all up to the next createpts"""
    n = int(re.search(r'\n +Total +(\d+)', rep)[1])
    ck(name + ': cells', '%d, about %d' % (n, cells),
       abs(n / cells - 1) < 0.15)
    m = re.search(r'all (\d+) vertices connected', rep)
    ck(name + ': every vertex connected', m and m[0], m is not None)
    for q in ('Delaunay violations', 'negative volumes',
              'negative coefficients'):
        k = int(re.search(r'\n  ' + q + r' +(\d+)', rep)[1])
        ck('%s: %s' % (name, q), k, k == 0)
    m = re.search(r'\n  (\d+) of (\d+) faces are off by more than 10', rep)
    s = int(m[1]) / int(m[2]) if m else 0.0
    ck(name + ': faces more than 10% off', '%.2f %%, at most %g %%' % (
        100 * s, 100 * foff), s <= foff)

    P, T, _, A = C.read_avs(os.path.join(work, plc + '.inp'))
    S = (P, T) + tuple([int(x) for x in A[k]]
                       for k in ('itetclr0', 'itetclr1'))
    o = P[0]                       # for large coordinates
    vol = C.volumes([C.sub(p, o) for p in P], *S[1:])
    got = {int(a): (float(b), float(c)) for a, b, c in re.findall(
        r'\n +(\d+) +(\S+) +(\S+) +-?[\d.]+ %', rep)}
    ck(name + ': materials', sorted(got), set(got) == {k for k in vol if k})
    for k, (a, b) in sorted(got.items()):
        ck('%s: volume of material %d' % (name, k),
           'cells %.6g, model %.6g' % (a, vol[k]),
           abs(a / vol[k] - 1) < voff and abs(b / vol[k] - 1) < 1e-5)

    with open(os.path.join(work, name + '_vor.inp')) as f:
        nn, nc, na = (int(x) for x in f.readline().split()[:3])
        X = [tuple(float(x) for x in f.readline().split()[1:4])
             for _ in range(nn)]
        for _ in range(nc):
            f.readline()
        names = [f.readline().split(',')[0].strip()
                 for _ in range(int(f.readline().split()[0]))]
        k = names.index('imt1') + 1
        imt = [int(f.readline().split()[k]) for _ in range(nn)]
    rnd = random.Random(4)
    # up to 400,000 pairs of a vertex and a triangle
    pick = rnd.sample(range(nn), min(nn, 400000 // len(T)))
    bad = [i for i in pick if inside(X[i], S) != (
        0 if imt[i] == 99 else imt[i])]
    ck(name + ': vertices in their material', '%d of %d tested are not' % (
        len(bad), len(pick)), not bad)


def main(work, logs):
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        ck = Checks()
        with open(os.path.join(work, name + '.lgi')) as f:
            cmd = '\n'.join(x for x in re.sub(r'&\n +', '', f.read())
                            .split('\n') if x.startswith('createpts'))
        try:
            with open(os.path.join(work, name + '.out'),
                      errors='replace') as f:
                out = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in out and
               'Program received signal' not in out and
               'MMVERIFY' not in out)
            ck('ERROR lines', out.count('ERROR'), 'ERROR' not in out)
            reps = out.split('\ncreatepts / conforming_voronoi: the '
                             'surfaces ')[1:]
            for rep, c in zip(reps, CASES[name[:4]]):
                mesh(ck, work, rep, *c)
            ck('meshes', len(reps), len(reps) == len(CASES[name[:4]]))
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-18s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, None))
    write_case_page(
        HERE, logs, 'test_cvor_rough',
        '<code>createpts / conforming_voronoi</code> on closed surfaces '
        'that are rough or steep: a triangle turned far from the smoothed '
        'surface, or on the other side of a vertex, was taken for another '
        'surface, and the command stopped.', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
