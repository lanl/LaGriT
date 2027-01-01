"""check_cvor_rough.py WORK LOGS: checks test_cvor_rough's runs.

Python 3 standard library only. That there is a mesh at all is the point of
this suite. Then: what cv_check says must hold; the volumes that it
compares with are computed here from the triangles; and the vertices with a
material must be inside it, the ghosts outside (some hundred of them, with
the solid angle of the surface around it). Writes summary.html
(../cv_dual_tools), with a picture of each case: its surface, and a cut
through the cells. cr07: at thousands of points of the surface, the nearest
vertex inside and the nearest outside must be about as far away. cr08: it
must be quick. cr09: what h_floor saves at a fold, and that it says where
surfaces cross. cr05 and cr06 must stop: whether the two triangles that
the message names touch or cross is found here again, with exact fractions.
"""

import bisect
import math
import os
import random
import re
import sys
from fractions import Fraction

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, '..', 'test_cv_check'))
sys.path.insert(0, os.path.join(HERE, '..', 'test_conforming_voronoi'))
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import cvlib as C  # noqa: E402
import cvorlib as V  # noqa: E402
from make_cvor_rough import CROSS2, CROSS3, STOPS  # noqa: E402
from pagekit import read_cases, write_case_page  # noqa: E402
from surfdraw import COLORS, surface_view  # noqa: E402
from svgdraw import Svg  # noqa: E402
from tricross import common, crossing  # noqa: E402

# case: for each mesh its name, its surface, how many cells about, how far a
# volume may be off, how many of the faces may be more than 10% off, and its
# h_ceiling
CASES = {
    'cr01': [('cone14', 'cone14', 550, 0.001, 0.001, 0.3)],
    'cr02': [('cone100', 'cone100', 2350, 0.015, 0.003, 0.3),
             ('cone100b', 'cone100', 2350, 0.015, 0.003, 0.3),
             ('cone_utm', 'cone_utm', 2350, 0.015, 0.003, 0.3)],
    'cr03': [('sphere', 'sphere', 15600, 0.002, 0.06, 0.2)],
    'cr04': [('units', 'units', 41200, 0.001, 0.01, 1.0)],
    'cr07': [('coarse', 'coarse', 3100, 0.003, 0.01, 0.25),
             ('finer', 'sphere', 14000, 0.002, 0.01, 0.25)],
    'cr08': [('tiny', 'tiny', 3450, 0.003, 0.01, 0.25)],
    'cr09': [('fold', 'fold', 7790, 0.01, 0.005, 0.15),
             ('floor', 'fold', 1460, 0.01, 0.005, 0.15)]}
# where a cell once stuck out (x, y, z), for the pictures of cr07
HOLES = {'coarse': (-0.3724, -0.1731, 0.8664),
         'finer': (-0.9410, 0.2049, 0.2448)}
# how far the two parts are from each other, where that is known
APART = {'near': 1e-9, 'close': 1e-8}


def uneven(S, X, imt, h, n=20000):
    """At n random points of the surface: the distances to the nearest vertex
    inside and to the nearest outside; their difference as a share of the
    larger one. 0 where the faces of the cells lie on the surface; large where
    a cell sticks out. Out: the largest, and where"""
    P, T = S[:2]
    bins, w = {}, h / 2            # the vertices in boxes of size w
    for p, m in zip(X, imt):
        bins.setdefault(tuple(math.floor(x / w) for x in p),
                        []).append((p, m == 99))
    area = [0.0]                   # so that all points are equally likely
    for t in T:
        a, b, c = (P[v] for v in t)
        k = C.cross(C.sub(b, a), C.sub(c, a))
        area.append(area[-1] + math.sqrt(C.dot(k, k)))
    rnd, most, at = random.Random(5), 0.0, None
    for _ in range(n):
        t = T[bisect.bisect(area, rnd.random() * area[-1]) - 1]
        u, v = rnd.random(), rnd.random()
        if u + v > 1:
            u, v = 1 - u, 1 - v
        a, b, c = (P[q] for q in t)
        p = tuple(a[k] + u * (b[k] - a[k]) + v * (c[k] - a[k])
                  for k in range(3))
        d = [h, h]                 # no cell is wider
        i, j, k = (math.floor(x / w) for x in p)
        for x in range(i - 2, i + 3):
            for y in range(j - 2, j + 3):
                for z in range(k - 2, k + 3):
                    for q, out in bins.get((x, y, z), ()):
                        r = C.sub(p, q)
                        d[out] = min(d[out], math.sqrt(C.dot(r, r)))
        e = abs(d[0] - d[1]) / max(d)
        if e > most:
            most, at = e, p
    return most, at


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


def stop(ck, name, kind, S, rep):
    """What createpts says where it must stop. Out: the two triangles, and
    the place"""
    P, T = S[:2]
    head = '(two parts of|a place in) %s\n' % name
    m = re.search(head, rep)
    want = 'a place in' if kind == 'narrow' else 'two parts of'
    ck(name + ': stopped', m and m[1], m and m[1] == want)
    m = re.search(r'(?:triangles|line cells) (\d+) and (\d+)', rep)
    a, b = (int(x) - 1 for x in m.groups())
    A, B = ([P[v] for v in T[k]] for k in (a, b))
    both = [[Fraction(x) for x in P[v]] for v in T[a] if v in T[b]]
    meet = any(p not in both for p in common(A, B))
    ck(name + ': %d and %d' % (a + 1, b + 1), '%s, %d common vertices' % (
        'touch or cross' if meet else 'do not touch', len(both)),
        meet == (kind != 'narrow') and (kind == 'narrow' or
                                        bool(both) == (kind == 'cross')))
    ck(name + ': says so', kind, {
        'touch': 'touch or cross without a common vertex',
        'cross': 'cross or lie on each other',
        'narrow': 'is too narrow'}[kind] in rep)
    at = [float(x) for x in re.search(r'\n  at +(\S+) +(\S+) +(\S+)',
                                      rep).groups()]
    size = max(max(p[k] for p in P) - min(p[k] for p in P) for k in range(3))
    d = max(C.d_tri(at, *(Q if len(Q) == 3 else Q + Q[1:])) for Q in (A, B))
    ck(name + ': the place is on both', 'within %.1g' % d, d < 2e-6 * size)
    if kind == 'narrow':
        m = re.search(r'They are (\S+) apart there, and have (.*)\.', rep)
        x = float(m[1])
        ck(name + ': apart', m[1], abs(x / APART[name] - 1) < 0.01
           if name in APART else 0 < x < 1e-6 * size)
        ck(name + ': in common', m[2], m[2] == (
            'no common vertex', 'a common vertex', 'a common edge')[len(both)])
    return a, b, at


def stop_picture(path, shown):
    """Each model, the two triangles (or line cells) in red, and the place"""
    n = len(shown)
    s = Svg(250 * min(n, 4), 260 * ((n + 3) // 4))
    for k, (name, S, (a, b, at)) in enumerate(shown):
        x0, y0 = 250 * (k % 4) + 15, 260 * (k // 4)
        s.text(x0, y0 + 20, name, size=14, bold=True)
        P, T = S[:2]
        if len(T[0]) == 3:
            surface_view(s, S, (x0, y0 + 40, 215, 200), (a, b), at)
            continue
        lo = [min(p[i] for p in P) for i in (0, 1)]
        hi = [max(p[i] for p in P) for i in (0, 1)]
        f = min(215 / (hi[0] - lo[0]), 200 / (hi[1] - lo[1]))

        def q(p):
            return x0 + f * (p[0] - lo[0]), y0 + 40 + f * (hi[1] - p[1])
        for i, t in enumerate(T):
            s.polyline([q(P[v]) for v in t], width=2.5 if i in (a, b) else 1,
                       color='#d1242f' if i in (a, b) else '#4a5a66')
        s.circle(*q(at), 3.5, fill='#222')
    s.save(path)


def cut_view(s, S, X, imt, y, h, box, window=None):
    """Draw the cut at y into box: the cells by their material, and the
    surface S in red. h: the largest radius of a ball, so no cell is wider
    than about 2 h. window: only x0, z0, x1, z1 of it."""
    P, T = S[:2]
    lo = [min(p[k] for p in P) for k in (0, 2)]
    hi = [max(p[k] for p in P) for k in (0, 2)]
    if window:
        lo, hi = list(window[:2]), list(window[2:])
    f = min(box[2] / (hi[0] - lo[0]), box[3] / (hi[1] - lo[1]))
    x0 = box[0] + (box[2] - f * (hi[0] - lo[0])) / 2

    def at(p):
        return x0 + f * (p[0] - lo[0]), box[1] + f * (hi[1] - p[1])

    def part(Q):
        """of polygon Q, what is in the window"""
        for a, b, c in ((-1, 0, -lo[0]), (1, 0, hi[0]), (0, -1, -lo[1]),
                        (0, 1, hi[1])):
            Q = V.clip(Q, a, b, c)
        return Q

    wide = 2.5 * h
    near = [(p, m) for p, m in zip(X, imt) if not window or all(
        a - wide < v < b + wide for a, b, v in zip(lo, hi, (p[0], p[2])))]
    for m, Q in V.section([p for p, _ in near], [m for _, m in near], y, 99,
                          wide):
        Q = part(Q)
        if len(Q) > 2:
            s.polygon([at(p) for p in Q], fill=COLORS[(m - 1) % 3][0],
                      stroke='#4a5a66', width=0.5)
    # where the triangles cross the cut
    for t in T:
        e = []
        for i in range(3):
            a, b = P[t[i]], P[t[(i + 1) % 3]]
            if (a[1] - y) * (b[1] - y) < 0:
                u = (y - a[1]) / (b[1] - a[1])
                e.append((a[0] + u * (b[0] - a[0]), a[2] + u * (b[2] - a[2])))
        if len(e) == 2:
            e = part(e)             # two corners: V.clip gives both twice
            if len(e) > 1:
                s.polyline([at(p) for p in e[:2]], color='#d1242f', width=1.3)


def picture(path, name, S, X, imt, h):
    """The surface; a cut near the middle; for a cone also its tip, and for
    cr07 the place where a cell once stuck out."""
    tip, hole = name.startswith('cone'), HOLES.get(name)
    s = Svg(1060 if tip or hole else 760, 400)
    P = S[0]
    lo = [min(p[k] for p in P) for k in range(3)]
    hi = [max(p[k] for p in P) for k in range(3)]
    y = lo[1] + 0.497 * (hi[1] - lo[1])
    s.text(12, 20, '%s: %d triangles' % (name, len(S[1])), size=14, bold=True)
    surface_view(s, S, (12, 45, 340, 340))
    s.text(390, 20, 'a cut through the %d cells' % sum(
        m != 99 for m in imt), size=14, bold=True)
    s.text(390, 36, 'red: the surface', size=12, color='#d1242f')
    cut_view(s, S, X, imt, y, h, (390, 45, 350, 340))
    if tip:
        s.text(770, 20, 'its tip', size=14, bold=True)
        cut_view(s, S, X, imt, y, h, (770, 45, 280, 340),
                 (-0.14, 1.68, 0.14, 2.02))
    if hole:
        x, y, z = hole
        s.text(770, 20, 'where a cell stuck out', size=14, bold=True)
        s.text(770, 36, 'a cut at y = %g' % y, size=12)
        cut_view(s, S, X, imt, y, h, (770, 45, 280, 340),
                 (x - 0.28, z - 0.34, x + 0.28, z + 0.34))
    s.save(path)


def floor_picture(path, fine, rough):
    """cr09: the ball with its fold, and the cells at the fold in both
    meshes"""
    s = Svg(1120, 400)
    S = fine[1]
    s.text(12, 20, 'a ball with a fold', size=14, bold=True)
    surface_view(s, S, (12, 45, 340, 340))
    for k, (t, (_, _, X, imt, h)) in enumerate((('without h_floor', fine),
                                                ('h_floor 0.03', rough))):
        x0 = 380 + 370 * k
        s.text(x0, 20, '%s: %d cells' % (t, sum(m != 99 for m in imt)),
               size=14, bold=True)
        s.text(x0, 36, 'a cut through the fold', size=12)
        # across the fold, a little beside its highest point
        cut_view(s, S, X, imt, 0.0137, h, (x0, 45, 350, 340),
                 (-0.13, 0.88, 0.13, 1.14))
    s.save(path)


def floor(ck, reps):
    """cr09: what the reports of its four runs say about h_floor. The last
    two models cross themselves."""
    for k, (name, f) in enumerate((('fold', None), ('floor', 0.03),
                                   ('box2', 0.1), ('flat2', 0.05))):
        r = float(re.search(r'smallest (?:ball|disk): radius (\S+),',
                            reps[k])[1])
        ck(name + ': smallest', r, r < 0.001 if f is None else r == f)
        m = re.search(r'(\d+) of (\d+) (ball|disk)s are at h_floor', reps[k])
        ck(name + ': at h_floor', m and m[0], m is None if f is None else
           0 < int(m[1]) < int(m[2]) and m[3] == (
               'disk' if name == 'flat2' else 'ball'))
        w = re.search(r'WARNING .*: (\d+) pairs of (triangles|lines) cross or '
                      r'touch,\n  the first (\d+) and (\d+) at', reps[k])
        if k < 2:
            ck(name + ': nothing crosses', 'no WARNING', w is None)
            continue
        P, T = (CROSS3, CROSS2)[k - 2][:2]
        n = len(crossing(P, T)) if k == 2 else 2     # 2D: by hand
        ck(name + ': pairs that cross', '%s, %d' % (w and w[1], n),
           w and int(w[1]) == n)
        A, B = ([P[v] for v in T[int(q) - 1]] for q in (w[3], w[4]))
        ck(name + ': %s and %s do' % (w[3], w[4]), 'exact fractions',
           bool(common(A, B)))


def mesh(ck, work, rep, name, plc, cells, voff, foff, h):
    """One mesh. rep: createpts' report and all up to the next createpts.
    Out: what its picture needs: name, surface, vertices, materials, h"""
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
    return name, S, X, imt, h


def main(work, logs):
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        ck, pic = Checks(), None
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
            models = STOPS.get(name[:4], [])
            n = out.count('ERROR')
            ck('ERROR lines', n, n == len(models))
            reps = re.split(r'\ncreatepts / conforming_voronoi: the '
                            r'(?:surfaces|lines) ', out)[1:]
            if models:
                ck('models', len(reps), len(reps) == len(models))
                pic = name + '.svg'
                stop_picture(os.path.join(logs, pic), [
                    (n, S, stop(ck, n, kind, S, rep))
                    for rep, (n, kind, S) in zip(reps, models)])
                raise StopIteration
            if name.startswith('cr09'):
                floor(ck, reps)
                shown = [mesh(ck, work, rep, *c)
                         for rep, c in zip(reps, CASES['cr09'])]
                pic = name + '.svg'
                floor_picture(os.path.join(logs, pic), *shown)
                raise StopIteration
            for rep, c in zip(reps, CASES[name[:4]]):
                shown = mesh(ck, work, rep, *c)
                if c[0] in HOLES:
                    e, at = uneven(*shown[1:])
                    ck(c[0] + ': no cell sticks out', 'distances to the two '
                       'sides at most %.0f %% different, at %.3f %.3f %.3f' %
                       ((100 * e,) + tuple(at)), e < 0.4)
                if pic is None:     # the first mesh of each case
                    pic = name + '.svg'
                    picture(os.path.join(logs, pic), *shown)
            if name.startswith('cr08'):
                m = re.search(r'CREATEPTS .*Done, ([\d.]+) s', out)
                ck('time', '%s s, under 20 s' % (m[1] if m else 'under 1'),
                   not m or float(m[1]) < 20)
            ck('meshes', len(reps), len(reps) == len(CASES[name[:4]]))
        except StopIteration:
            pass
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-18s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, pic))
    write_case_page(
        HERE, logs, 'test_cvor_rough',
        '<code>createpts / conforming_voronoi</code> on closed surfaces '
        'that are rough or steep: a triangle turned far from the smoothed '
        'surface, or on the other side of a vertex, was taken for another '
        'surface, and the command stopped. The pictures: the surface, and a '
        'cut through the cells of the first mesh.', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
