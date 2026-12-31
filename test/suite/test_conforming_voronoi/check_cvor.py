"""check_cvor.py WORK LOGS: judge the runs of test_conforming_voronoi.

For every mesh, with separate code (cvorlib.py):

  volumes   the control volumes of each material add up to its volume in
            the model: to 1e-6 where all surfaces are flat
  areas     2D: every Voronoi cell is computed again from the seeds, and
            is the .stor file's
  exclude   the .stor file without the ghosts is that part of the one with
            them
  flow      steady flow, solved with the .stor file's coefficients and
            compared with the exact head. If a face between two materials
            were not on the interface, or not square to the line between
            its two vertices, the head could not be exact
  cv_check  LaGriT's own check: no face is more than 5% off
  report    LaGriT's numbers are those of the vertices it wrote
"""
import math
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, '..', 'cv_dual_tools')]
import cvorlib as V  # noqa: E402
from make_cvor import DECKS, DIP, ERRORS, MODELS, SHIFTED, UTM  # noqa: E402
from pagekit import read_cases, write_case_page  # noqa: E402
from svgdraw import Svg  # noqa: E402

COLORS = ['#8ecae6', '#ffd166', '#a8dba8', '#f4a6a6']
K = {1: 1.0, 2: 10.0, 3: 0.1}
# How many cells each mesh had when the suite was written. Another seed
# changes it by 3%, rarely 10%, and so does a computer that rounds differently
CELLS = {
    'one': 147, 'layers2': 165, 'layers3': 184, 'dip': 172, 'dip_utm': 172,
    'lens_1': 178, 'lens_2': 555, 'lens_4': 2047, 'well_1': 218,
    'well_2': 573, 'well_4': 2039, 'near2': 169, 'near3': 623,
    'circles': 396, 'cube': 672, 'last': 431, 'slab': 2023,
    'slab_utm': 2005, 'slab3': 2920, 'fault': 5952, 'sphere_1': 3905,
    'sphere_2': 5981, 'ring': 4955, 'column': 647, 'edges': 745, 'sharp2': 78,
    'needle': 7156,
    'sharp3': 1556, 'inside2': 165, 'inside3': 2023}


class Checks:
    """The rows of a case's table: what, value, PASS or FAIL."""

    def __init__(self):
        self.rows = []

    def __call__(self, what, value, ok):
        self.rows.append((what, str(value), 'PASS' if ok else 'FAIL'))


# ---- the exact heads

def layered(levels):
    """Flow along and across layers: a straight line in each, with the same
    flow through every interface. levels: the heights of the interfaces."""
    def head(p):
        """the head at p; the height is its last coordinate that counts"""
        y, h, low = p[1], p[0], 0.0
        for m, top in enumerate(list(levels) + [math.inf]):
            if y < top or top == math.inf:
                return h + (y - low) / K[m + 1]
            h += (top - low) / K[m + 1]
            low = top
        return h
    return head


def across(a, b, up=1, start=(0.0, 0.0, 0.0)):
    """The same for one dipping interface: at the height a + b x (up: which
    coordinate is the height)."""
    c = math.sqrt(1 + b * b)

    def head(p):
        """1 along the interface, 1 of flow across it"""
        q = [u - v for u, v in zip(p, start)]
        d = (q[up] - a - b * q[0]) / c
        side = 0.7 * q[1] if up == 2 else 0.0
        return (q[0] + b * (q[up] - a)) / c + side + d / K[1 if d < 0 else 2]
    return head


def inclusion(center, r, dim):
    """Uniform flow past a circle (dim 2) or a sphere (3) of material 2."""
    f = (K[1] - K[2]) / ((dim - 1) * K[1] + K[2])

    def head(p):
        """Carslaw and Jaeger's classical answer"""
        q = [u - v for u, v in zip(p, center)]
        s = math.sqrt(sum(u * u for u in q))
        return q[0] * (1 + f * (1 if s < r else (r / s) ** dim))
    return head


def radial(center, r):
    """Thiem: the head at a well of radius r is 0."""
    return lambda p: math.log(math.hypot(p[0] - center[0],
                                         p[1] - center[1]) / r)


# ---- one mesh

class Judge:
    """The checks of a case."""

    def __init__(self, case, work, text, ck):
        self.case, self.work, self.text, self.ck = case, work, text, ck
        self.shown = []
        self.blocks = [b.split('CREATEPTS conforming_voronoi: Done')[0]
                       for b in text.split('createpts / conforming_voronoi: '
                                           'the ')[1:]]
        self.checks = re.findall(
            r'over the local feature size +(\d+) \( *[\d.]+%\) +(\d+)',
            text)

    def mesh(self, model, name=None, ghost=2, near=1e-6, head=None,
             limit=1e-5, lone=0, half=0, off=0):
        """near: how close the volumes must be to the model's, as a share;
        head, limit: the exact head, and how far the largest error may be;
        lone, half: how many seeds may have no partner, or a covered one;
        off: how many faces
        cv_check may find more than 5% off. Out: the mean error.
        (Of two vertices that nearly coincide one is dropped. That can move
        a face by up to about 1% of a cell, in one flat model of ten)"""
        name = name or model
        many = sum('conforming_voronoi' in c for c in DECKS[self.case]) > 1

        def ck(what, value, ok):
            self.ck((name + ': ' if many else '') + what, value, ok)
        P, C = MODELS[SHIFTED.get(model, model)]()
        two = len(C[0]) == 4
        path = os.path.join(self.work, name)
        X, m = V.read_seeds(path + '_s.inp')
        real = [i for i in range(len(X)) if m[i] != ghost]
        full, a = V.read_stor(path + '_f.stor')
        vol, b = V.read_stor(path + '_r.stor')
        ck('cells', '%d, and %d ghosts' % (len(real), len(X) - len(real)),
           len(vol) == len(real) and len(full) == len(X))
        ck('about as many as expected', CELLS[name],
           abs(len(real) / CELLS[name] - 1) < 0.15)

        # report
        r = self.blocks.pop(0)
        said = {int(u): int(v) for u, v in re.findall(
            r'\n +(\d+) +(\d+) +[\d.]+% *(?=\n)', r)}
        said.update((int(u), int(v)) for v, u in re.findall(
            r'\n +ghosts +(\d+) +\(imt (\d+), outside', r))
        count = {u: m.count(u) for u in set(m)}
        ck('report: seeds of each material', said, said == count)
        q = [int(v) for v in re.search(
            r'without a partner: (\d+), pairs half covered: (\d+)',
            r).groups()]
        ck('seeds without a partner, pairs half covered', q,
           (q[0] > 0 or lone < 200) and
           q[0] <= lone and q[1] <= half)
        q = [float(v) for v in re.search(
            r'smallest radius +(\S+), at +(\S+) +(\S+) +(\S+)', r).groups()]
        big = float(re.search(r'largest radius +(\S+),', r).group(1))
        self.small = q[0], q[1:]
        ck('smallest radius, largest', '%g, %g' % (q[0], big),
           0 < q[0] < big)

        # volumes
        want = V.content(P, C)
        got = {}
        for i, v in zip(real, vol):
            got[m[i]] = got.get(m[i], 0.0) + v
        for u in sorted(want):
            e = abs(got.get(u, 0.0) / want[u] - 1)
            ck('%s of material %d' % ('area' if two else 'volume', u),
               '%.10g, of the model %.10g, off by %.1e'
               % (got.get(u, 0.0), want[u], e), e < near)
        cells = {}
        if two:
            size = max(max(p) for p in P) / 20
            near_ = V.neighbors(X, size)
            cells = {i: V.cell2(X, near_, i, 64 * size) for i in real}
            e = max(abs(V.area(cells[i]) - v) / v
                    for i, v in zip(real, vol))
            ck('every cell again from the seeds',
               'areas off by at most %.1e' % e, e < 1e-7)
        num = {i: k for k, i in enumerate(real)}
        e = max(abs(full[i] - v) / v for i, v in zip(real, vol))
        big = max(b.values())
        d = max(abs(c - b.get((num[i], num[j]), 0.0)) / big
                for (i, j), c in a.items() if i in num and j in num)
        ck('.stor without the ghosts', 'the same numbers: volumes %.1e, '
           'coefficients %.1e' % (e, d), e < 1e-9 and d < 1e-9)
        ck('smallest coefficient in the model', '%.1e' % min(b.values()),
           min(b.values()) > -1e-9 * big)

        # flow
        mean = None
        if head:
            fixed = {i for i in range(len(X)) if m[i] == ghost}
            worst, mean = V.flow(X, [0 if i in fixed else u for i, u in
                                     enumerate(m)], a, fixed, K, head)
            ck('steady flow, error of the head',
               'largest %.1e, mean %.1e of its range' % (worst, mean),
               worst < limit)
        if not two and self.checks:
            f5, f10 = self.checks[0][0], self.checks[0][1]
            self.checks = self.checks[2:]
            ck('cv_check: faces more than 5%, 10% off', '%s, %s' % (f5, f10),
               int(f5) <= off and int(f10) == 0)
        self.shown.append((name, X, m, ghost, cells, P))
        return mean

    def radius(self):
        """The smallest radius in the next report."""
        return float(re.search(r'smallest radius +([\d.E+-]+)',
                               self.blocks[0]).group(1))

    def smaller(self, errors, factor):
        """Each error is under factor x the one before."""
        self.ck('the mean error gets smaller', ', '.join(
            '%.1e' % e for e in errors),
            all(b < factor * a for a, b in zip(errors, errors[1:])))


# ---- the cases

def cv01(j):
    """one material"""
    j.mesh('one', head=layered([]))


def cv02(j):
    """two layers"""
    j.mesh('layers2', ghost=3, head=layered([20.0]))


def cv03(j):
    """three layers"""
    j.mesh('layers3', ghost=4, head=layered([15.0, 30.0]))


def cv04(j):
    """a dip, a grid, UTM"""
    head = across(25 - DIP, DIP / 50)
    j.mesh('dip', ghost=3, head=head)
    a, b = 25 - DIP, DIP / 50
    for name, what, edge in (('grid', 'a grid of 21 x 11 vertices', 0.0),
                             ('moved', 'the same, a row of vertices on the '
                              'contact', 1e-9)):
        X, _ = V.read_seeds(os.path.join(j.work, name + '_s.inp'))
        _, c = V.read_stor(os.path.join(j.work, name + '_f.stor'))
        m = [1 if p[1] < a + b * p[0] - edge else 2 for p in X]
        fixed = {i for i, p in enumerate(X) if p[0] in (0.0, 100.0) or
                 p[1] in (0.0, 50.0)}
        worst, mean = V.flow(X, m, c, fixed, K, head)
        j.ck('for comparison, ' + what, 'largest error %.1e, mean %.1e'
             % (worst, mean), worst > 1e-3)
    j.mesh('dip_utm', ghost=3, head=across(25 - DIP, DIP / 50, 1, UTM))


def cv05(j):
    """a lens"""
    j.smaller([j.mesh('lens', 'lens_%d' % n, 3, 0.05 / n,
                      inclusion((50., 25.), 10., 2), 0.02 / n)
               for n in (1, 2, 4)], 0.7)


def cv06(j):
    """a well"""
    def well(n):
        """one of them; the smallest disk must be at the well"""
        e = j.mesh('well', 'well_%d' % n, 2, 1e-4, radial((50., 25.), .5),
                   0.04)
        r, at = j.small
        j.ck('the smallest disk', '%g, at %g %g' % (r, at[0], at[1]),
             r < 0.3 and abs(math.hypot(at[0] - 50, at[1] - 25) - .5) < 1e-3)
        return e
    j.smaller([well(n) for n in (1, 2, 4)], 0.95)


def cv07(j):
    """an hfield"""
    for model, name, p, low, high, dim in (
            ('one', 'near2', (30., 20.), 0.3, 6.0, 2),
            ('cube', 'near3', (0.3, 0.4, 0.5), 0.03, 0.3, 3)):
        head = layered([])
        j.mesh(model, name, 2, head=head)
        X, m = j.shown[-1][1:3]
        vol, _ = V.read_stor(os.path.join(j.work, name + '_r.stor'))
        real = [q for q, u in zip(X, m) if u != 2]
        # in the inside, how wide is a cell compared with h there?
        r = []
        for q, v in zip(real, vol):
            d = math.sqrt(sum((a - b) ** 2 for a, b in zip(q, p)))
            h = min(high, low + 0.3 * d)
            if d < 3 * high:
                r.append(v ** (1.0 / dim) / h)
        r.sort()
        mid = r[len(r) // 2]
        j.ck(name + ': width of a cell over h', 'median %.2f, from %.2f to '
             '%.2f' % (mid, r[0], r[-1]), 0.5 < mid < 1.4 and r[-1] < 2)
        w = min(vol) ** (1.0 / dim)
        j.ck(name + ': smallest cell', '%.3g wide, h there %.3g' % (w, low),
             0.3 * low < w < 3 * low)


def cv08(j):
    """two circles"""
    j.mesh('circles', ghost=4, near=0.03, lone=4)
    vol, _ = V.read_stor(os.path.join(j.work, 'circles_r.stor'))
    w = [math.sqrt(v) for v in vol]
    j.ck('cells', 'from %.2g to %.2g wide' % (min(w), max(w)),
         min(w) < 0.2 and max(w) > 3)


def by_material(j, name, ghost):
    """A mesh of a manual example: its vertices, their materials, and the
    .stor file's volume of each material."""
    X, m = V.read_seeds(os.path.join(j.work, name + '_vor.inp'))
    vol, _ = V.read_stor(os.path.join(j.work, name + '.stor'))
    real = [u for u in m if u != ghost]
    with open(os.path.join(j.work, name + '.fehmn')) as f:
        f.readline()
        n = int(f.readline().split()[0])
    j.ck(name + '.fehmn, .stor', '%d vertices, no ghosts' % n,
         n == len(vol) == len(real))
    with open(os.path.join(j.work, name + '_cells.vtu'), 'rb') as f:
        k = re.search(rb'NumberOfCells="(\d+)"', f.read(2000))
    j.ck(name + '_cells.vtu', '%s cells' % (k and int(k.group(1))),
         bool(k) and int(k.group(1)) == n)
    got = {}
    for u, v in zip(real, vol):
        got[u] = got.get(u, 0.0) + v
    return X, m, got


def example2(j, name, size, want, ghost):
    """A 2D example of the manual page. want: material: (its area, how
    close, as a share)"""
    X, m, got = by_material(j, name, ghost)
    for u, (area, near) in want.items():
        e = abs(got.get(u, 0.0) / area - 1)
        j.ck('area of material %d' % u, '%.10g, of the model %.10g, off by '
             '%.1e' % (got.get(u, 0.0), area, e), e < near)
    near_ = V.neighbors(X, 0.05 * size[0])
    j.shown.append((name, X, m, ghost, {
        i: V.cell2(X, near_, i, 4 * size[0]) for i in range(len(X))
        if m[i] != ghost}, [(0., 0.), size]))


def cv09(j):
    """the manual's section with layers that pinch out"""
    # the units after condition, from its report
    want = {int(u): float(v) for u, v in re.findall(
        r'\n +(\d) +[\d.E+-]+ +([\d.E+-]+) +[\d.-]+%', j.text)}
    want[1] = 4000.0                    # not changed: 200 x 20, and a sine
    j.ck('units in the report', sorted(want), sorted(want) == [1, 2, 3, 4])
    j.ck('no small cells', '%g' % j.radius(), j.radius() > 1.0)
    example2(j, 'layers', (200., 80.),
             {u: (a, 0.02) for u, a in want.items()}, 5)


def cv10(j):
    """the manual's tunnel"""
    def arch(r, wall):
        """half a circle of 18 sides, on a rectangle"""
        return 9 * r * r * math.sin(math.pi / 18) + 2 * r * wall
    lining = arch(3.5, 3.5) - arch(3.0, 3.0)
    example2(j, 'tunnel', (100., 50.), {
        1: (2650 - arch(3.5, 3.5), 1e-3), 2: (2350.0, 1e-6),
        3: (lining, 0.01)}, 4)


def cv11(j):
    """a cube"""
    j.mesh('cube', head=layered([]))


def cv12(j):
    """a dip in 3D"""
    j.mesh('slab', ghost=3, head=across(1.0, 1.5 / 8, 2))
    j.mesh('slab_utm', ghost=3, head=across(1.0, 1.5 / 8, 2, UTM))


def cv13(j):
    """three layers in 3D"""
    j.mesh('slab3', ghost=4)


def cv14(j):
    """the fault"""
    j.mesh('fault', ghost=9)


def cv15(j):
    """a sphere"""
    j.smaller([j.mesh('sphere', 'sphere_%d' % n, 3, 0.03,
                      inclusion((0., 0., 0.), 1.5, 3), 0.03, 150, 100)
               for n in (1, 2)], 0.9)


def cv16(j):
    """a ring"""
    j.mesh('ring', near=1e-3, head=radial((0., 0.), .5), limit=0.02,
           lone=300, half=250)


def cv17(j):
    """the whole way"""
    n = [int(re.search(r': (\d+) vertices; now', b).group(1)) -
         int(re.search(r'ghosts +(\d+)', b).group(1)) for b in j.blocks]
    j.ck('cells without condition, with it', '%d, %d' % tuple(n),
         len(n) == 2 and n[0] > 3 * n[1])
    j.ck('cv_check: faces more than 5% off', j.checks[0][0],
         j.checks[0][0] == '0')
    with open(os.path.join(j.work, 'wedge.fehmn')) as f:
        f.readline()
        k = int(f.readline().split()[0])
    j.ck('wedge.fehmn', '%d vertices: no ghosts' % k, k == n[1])
    vol, _ = V.read_stor(os.path.join(j.work, 'wedge.stor'))
    j.ck('wedge.stor', '%d volumes, together %.10g of 48' % (
        len(vol), sum(vol)), len(vol) == n[1] and abs(sum(vol) - 48) < 1e-4)


def cv20(j):
    """the manual's pinch-out"""
    j.ck('compute / plc_check', 'Fit to mesh.', '  Fit to mesh.' in j.text)
    n = int(j.checks[0][0])
    j.ck('cv_check: faces more than 5% off', n, n == 0)
    X, m, got = by_material(j, 'pinch', 4)
    # the units' volumes, from condition's report
    want = {int(u): float(v) for u, v in re.findall(
        r'\n +(\d) +[\d.E+-]+ +([\d.E+-]+) +[\d.-]+%', j.text)}
    want[1] = 32.0
    e = max(abs(got[u] / want[u] - 1) for u in want)
    j.ck('volumes of the units', ', '.join('%.7g' % got[u] for u in
                                           sorted(got)) +
         ': off by at most %.1e' % e, len(want) == 3 and e < 1e-5)
    j.shown.append(('pinch', X, m, 4, {}, [(0., 0., 0.), (8., 4., 3.)]))


def cv21(j):
    """a column with eight sides"""
    for name, want in (('column', [3, 16, 16]), ('edges', [10, 24, 16])):
        j.mesh('column', name, head=layered([]))
        r = [int(v) for v in re.findall(
            r'patches: (\d+), feature lines: (\d+), corners: (\d+)',
            j.text)[name == 'edges']]
        j.ck(name + ': patches, lines, corners', r, r == want)


def cv22(j):
    """an edge of 20 degrees"""
    j.mesh('sharp2', head=layered([]))
    j.mesh('sharp3', head=layered([]))


def cv26(j):
    """an angle of 0.1 degrees"""
    j.mesh('needle', head=layered([]))


def cv23(j):
    """models that face the other way"""
    n = [j.text.count(q) for q in (
        'the section faces -z (right-hand rule): read from that side',
        'the triangles face from itetclr0 to itetclr1: turned')]
    j.ck('LaGriT says so, 2D and 3D', n, n == [1, 1])
    j.mesh('layers2', 'inside2', ghost=3, head=layered([20.0]))
    j.mesh('slab', 'inside3', ghost=3, head=across(1.0, 1.5 / 8, 2))


def cells_across(j, X, m, ghost, lines, height, step):
    """For each material, along vertical lines: how thick it is, and how
    many cells the line crosses in it. A cell is where its vertex is the
    nearest one. lines: their x (2D) or (x, y); returns {material: (cells
    of each line, smallest first)}."""
    out, w = {}, 0.05 * height
    for at in lines:
        # the vertices near the line are enough: cells are not wider
        far = 0.35 * height
        near = [(p[-1] if len(at) > 1 else p[1], sum(
            (a - b) ** 2 for a, b in zip(p, at)), i) for i, p in enumerate(X)
            if all(abs(a - b) < far for a, b in zip(p, at))]
        run, z = [], step / 2
        while z < height:
            i = min((q[1] + (q[0] - z) ** 2, q[2]) for q in near)[1]
            if m[i] != ghost and (not run or run[-1] != i):
                run.append(i)
            z += step
        k = 0
        while k < len(run):
            n = k
            while n < len(run) and m[run[n]] == m[run[k]]:
                n += 1
            out.setdefault(m[run[k]], []).append(len(set(run[k:n])))
            k = n
    return {u: sorted(c) for u, c in sorted(out.items())}


def enough(j, got, units):
    """4 were asked for: the median is 4 or more, not many more in the
    thin units, and a tenth of the lines may have fewer than 3"""
    for u, c in got.items():
        mid, low = c[len(c) // 2], c[len(c) // 10]
        j.ck('material %d: cells across' % u, 'median %d, a tenth has %d or '
             'less, %d lines' % (mid, low, len(c)),
             mid >= 4 and low >= 3 and (u not in units or mid <= 7))


def cv24(j):
    """cells_across in 2D"""
    X, m = V.read_seeds(os.path.join(j.work, 'across2_s.inp'))
    X = [p[:2] for p in X]
    j.ck('no mesh object is left behind', j.text.count('tmp'),
         'tmp' not in j.text)
    enough(j, cells_across(j, X, m, 5, [(4.0 * i + 2,) for i in range(50)],
                           80.0, 0.25), (2, 3))
    near = V.neighbors(X, 10.0)
    j.shown.append(('across2', X, m, 5, {
        i: V.cell2(X, near, i, 800.) for i in range(len(X)) if m[i] != 5},
        [(0., 0.), (200., 80.)]))


def cv25(j):
    """cells_across in 3D"""
    X, m = V.read_seeds(os.path.join(j.work, 'across3_s.inp'))
    j.ck('no mesh object is left behind', j.text.count('tmp'),
         'tmp' not in j.text)
    enough(j, cells_across(j, X, m, 4, [
        (0.8 * a + 0.4, 0.8 * b + 0.4) for a in range(10) for b in range(5)],
        3.0, 0.02), (2,))
    j.ck('cv_check: faces more than 5%, 10% off', j.checks[0],
         [int(k) for k in j.checks[0]] == [0, 0])
    j.ck('corners only: a WARNING', j.text.count('no ball at any'),
         j.text.count('WARNING createpts') == 1 and
         'no ball at any' in j.text)
    j.shown.append(('across3', X, m, 4, None, [(0., 0., 0.), (8., 4., 3.)]))


def cv18(j):
    """repeat"""
    A, B, D = (V.read_seeds(os.path.join(j.work, 'same_%s.inp' % c))
               for c in 'abc')
    j.ck('seed 1 twice', 'the same %d vertices' % len(A[0]), A == B)
    j.ck('seed 2', '%d vertices, others' % len(D[0]), A != D and
         abs(len(D[0]) - len(A[0])) < 0.1 * len(A[0]))


def cv19(j):
    """errors"""
    said = re.findall(r'\n(ERROR createpts[^\n]*)', j.text)
    j.ck('ERROR lines', '%d of %d commands' % (len(said), len(ERRORS)),
         len(said) == len(ERRORS))
    for (cmd, want), got in zip(ERRORS, said):
        j.ck(cmd.replace('createpts / conforming_voronoi', '...'),
             got.strip(), got.startswith(want))
    j.ck('commands with an error', j.text.count('error in command'),
         j.text.count('error in command') == len(ERRORS))
    # the cube with two triangles inside out: a warning
    w = j.blocks.pop()
    w, j.blocks = j.blocks.pop(), [w]
    n = re.search(r'the same material on both sides: (\d+)', w)
    j.ck('WARNING: pairs with the same material on both sides', n and
         n.group(1), n and 'WARNING' in w and
         j.text.count('WARNING createpts') == 1)
    j.mesh('cube', 'last', head=layered([]))


CASES = {f.__name__: f for f in (
    cv01, cv02, cv03, cv04, cv05, cv06, cv07, cv08, cv09, cv10, cv11, cv12,
    cv13, cv14, cv15, cv16, cv17, cv18, cv19, cv20, cv21,
    cv22, cv23, cv24, cv25, cv26)}


# ---- the pictures

def picture(path, shown):
    """The Voronoi cells, colored by material: all of them in 2D, a cut
    through the middle in 3D."""
    s = Svg(720, 390 * len(shown))
    for n, (name, X, m, ghost, cells, P) in enumerate(shown):
        real = [p for p, u in zip(X, m) if u != ghost]
        lo = [min(p[k] for p in P) for k in range(len(P[0]))]
        hi = [max(p[k] for p in P) for k in range(len(P[0]))]
        if name.endswith('utm'):
            lo = [a + b for a, b in zip(lo, UTM)]
            hi = [a + b for a, b in zip(hi, UTM)]
        if cells:
            polygons = [(m[i], c) for i, c in cells.items()]
            a, b = 0, 1
        else:
            y = lo[1] + 0.47 * (hi[1] - lo[1])
            width = 0.7 * max(q - p for p, q in zip(lo, hi))
            polygons = V.section(X, m, y, ghost, min(width, 2.2))
            a, b = 0, 2
        f = min(690 / (hi[a] - lo[a]), 340 / (hi[b] - lo[b]))
        s.text(12, 390 * n + 18, '%s: %d cells' % (name, len(real)), size=14,
               bold=True)
        for u, c in polygons:
            s.polygon([(12 + f * (q[0] - lo[a]),
                        390 * n + 28 + f * (hi[b] - q[1])) for q in c],
                      fill=COLORS[(u - 1) % 4], stroke='#4a5a66', width=0.5)
    s.save(path)


def main(work, logs):
    """Check every case, write the summary page. Returns 1 if one fails."""
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        key, ck, pic = name[:4], Checks(), None
        cmd = '\n'.join(dict.fromkeys(
            c for c in DECKS[name] if 'conforming' in c or 'connect' in c))
        try:
            with open(os.path.join(work, name + '.out'),
                      errors='replace') as f:
                text = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in text and
               'Program received signal' not in text)
            n = sum(l != l.rstrip(' ') for l in text.split('\n'))
            ck('lines that end with blanks', n, n == 0)
            if key != 'cv19':
                ck('ERROR lines', text.count('ERROR'), 'ERROR' not in text)
            j = Judge(name, work, text, ck)
            CASES[key](j)
            if j.shown:
                pic = key + '.svg'
                picture(os.path.join(logs, pic), j.shown)
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-14s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)),
            flush=True)
        rows.append((name, about, cmd, ck.rows, pic))
    write_case_page(
        HERE, logs, 'test_conforming_voronoi',
        '<code>createpts / conforming_voronoi</code> places vertices whose '
        'Voronoi cells follow the surfaces of a model, in 2D and 3D. The '
        'strongest check: steady flow is solved with the .stor file LaGriT '
        'writes and compared with the exact answer. The pictures are the '
        'cells (3D: a cut through the middle).', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
