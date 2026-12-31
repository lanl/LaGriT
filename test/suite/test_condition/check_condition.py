"""check_condition.py WORK LOGS: judge the runs of test_condition.

Every mesh that condition / thin_units made is looked at with separate
code (condlib.py: dictionaries of faces, volumes from the vertices):

  whole       the same total volume (2D: area; and edges for faces), no
              tet inside out, never three tets on a face, the same
              outside surface; the vertices of the model are still there,
              where they were
  surfaces    between two units there is either an old surface or a wall:
              nothing else is new, and every wall is where it was computed
              by hand
  units       each unit's volume, by hand
  imt, itp    imt1 is the largest unit at a vertex; itp1 is 0 inside, 2
              between units, 10 outside, 12 both
  report      every number in LaGriT's report is that of the mesh

The walls by hand: at a grid line x the layer is a x thick, straight up.
From its lower vertex to its upper surface it is a x cos(u), u the slope
of that one, and from its upper vertex to its lower surface a x cos(l).
The command takes the mean, and cuts where that is over x t_min. (All
values are straight lines in x, so the wall is flat.)
"""
import math
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import condlib as C  # noqa: E402
from make_condition import (  # noqa: E402
    DECKS, ERRORS, MODELS, T_MIN, UTM, WAVE_WIDTH, oblique, wave)
from pagekit import read_cases, write_case_page  # noqa: E402
from svgdraw import Svg  # noqa: E402

COLORS = ['#8ecae6', '#ffd166', '#a8dba8', '#f4a6a6', '#c8b6ff', '#ffb77a']


class Checks:
    """The rows of a case's table: what, value, PASS or FAIL."""

    def __init__(self):
        self.rows = []

    def __call__(self, what, value, ok):
        self.rows.append((what, str(value), 'PASS' if ok else 'FAIL'))


def wall(slope, low=0.0, over=1.6, t_min=T_MIN):
    """Where a layer that is slope x thick is cut; low: the slope of its
    lower surface."""
    up = math.cos(math.atan(low + slope))
    down = math.cos(math.atan(low))
    return over * t_min / (slope * (up + down) / 2.0)


def close(a, b, eps=1e-9):
    """The same number, to eps of the larger one."""
    return abs(a - b) <= eps * max(abs(a), abs(b), 1.0)


def report(text, name):
    """LaGriT's report of the mesh object name, as numbers.
    Out: (tets, vertices) before and after, {unit: (before, after)} of
    those that changed, {(from, to): volume}, [(from, to, percent, of)],
    its WARNING lines"""
    blocks = re.split(r'\n\s*condition/thin_units/', text)[1:]
    b = [t for t in blocks if t.startswith(name + '/')][-1]
    b = b.split('CONDITION thin_units: Done')[0]
    n = [int(v) for v in re.search(
        r'(?:tets|triangles): (\d+) -> (\d+), vertices: (\d+) -> (\d+)',
        b).groups()]
    vol = {int(u): (float(v), float(w)) for u, v, w in re.findall(
        r'\n +(\d+) +([\d.E+-]+) +([\d.E+-]+) +(?:[-\d.]+%|gone)', b)}
    # the report has all units
    vol = {u: x for u, x in vol.items() if x[0] != x[1]}
    went = {(int(u), int(w)): float(v) for u, w, v in re.findall(
        r'\n +(\d+) -> (\d+): (?:volume|area) *([\d.E+-]+),', b)}
    pct = [(int(u), int(w), float(v), int(z)) for u, w, v, z in re.findall(
        r'\n +(\d+) -> (\d+): (?:volume|area)[^,]*, *([\d.]+)% of (\d+)',
        b)]
    return n, vol, went, pct, re.findall(r'WARNING[^\n]*', b)


class Judge:
    """The checks that every new mesh must pass."""

    def __init__(self, case, work, text, ck):
        self.case, self.work, self.text, self.ck = case, work, text, ck
        self.shown = []

    def mesh(self, model, name, walls, volumes, warnings=0, part=''):
        """model: its name; name: the new mesh object, without mo_;
        walls: functions, one per cut: 0 at a point of the model that is
        on it; volumes: {unit: volume} by hand."""
        def ck(what, value, ok):
            self.ck(part + what, value, ok)
        X0, T0, U0 = MODELS[model]()
        X, T, U, att = C.read_avs(os.path.join(
            self.work, '%s_%s.inp' % (self.case, name)))
        self.shown.append((name, (X0, T0, U0), (X, T, U)))
        big = max(abs(v) for p in X0 for v in p)

        # whole
        v0, v1 = C.volumes(X0, T0, U0), C.volumes(X, T, U)
        ck('total volume', '%.10g, was %.10g' % (sum(v1.values()),
                                                 sum(v0.values())),
           close(sum(v1.values()), sum(v0.values()), 1e-9))
        # (triangles that all face -z must still do so)
        down = all(C.size(X0, t) < 0 for t in T0)
        low = min(C.size(X, t) * (-1 if down else 1) for t in T)
        ck('smallest cell', '%.2e, over 0' % low, low > 0)
        same = len(X) >= len(X0) and all(
            abs(a - b) <= 1e-12 * big
            for p, q in zip(X0, X) for a, b in zip(p, q))
        ck('vertices of the model', '%d, where they were' % len(X0), same)
        f0, f1 = C.faces(T0), C.faces(T)
        ck('tets on a face', 'at most %d' % max(map(len, f1.values())),
           max(map(len, f1.values())) == 2)
        out0 = sum(C.side_size(X0, f) for f, t in f0.items() if len(t) == 1)
        out1 = sum(C.side_size(X, f) for f, t in f1.items() if len(t) == 1)
        ck('outside surface', '%.8g, was %.8g' % (out1, out0),
           close(out0, out1, 1e-8))

        # surfaces. A face between two units is old if it lies in a face
        # that was between two units: its middle is in the plane of one
        # and inside it
        old = [f for f, t in f0.items()
               if len(t) == 2 and U0[t[0]] != U0[t[1]]]
        spots = OldFaces(X0, old)
        lost = used = 0
        on_wall = [0] * len(walls)
        for f, t in f1.items():
            if len(t) != 2 or U[t[0]] == U[t[1]]:
                continue
            hit = [k for k, w in enumerate(walls)
                   if all(abs(w(X[v])) < 1e-7 for v in f)]
            if hit:
                on_wall[hit[0]] += 1
            elif spots.on(tuple(sum(X[v][k] for v in f) / len(f)
                                for k in range(3))):
                used += 1
            else:
                lost += 1
        ck('faces between units', '%d on old surfaces, %s on the walls, '
           '%d elsewhere' % (used, on_wall, lost),
           lost == 0 and all(on_wall))
        ck('new vertices', '%d, all on the walls' % (len(X) - len(X0)),
           all(any(abs(w(p)) < 1e-7 for w in walls) for p in X[len(X0):]))

        # units
        for u in sorted(set(v0) | set(volumes)):
            ck('volume of unit %d' % u,
               '%.9g, by hand %.9g' % (v1.get(u, 0.0), volumes.get(u, 0.0)),
               close(v1.get(u, 0.0), volumes.get(u, 0.0), 1e-8))

        # imt, itp
        top, between, outside = [0] * len(X), set(), set()
        for t, u in zip(T, U):
            for v in t:
                top[v] = max(top[v], u)
        for f, t in f1.items():
            if len(t) == 1:
                outside.update(f)
            elif U[t[0]] != U[t[1]]:
                between.update(f)
        ck('imt1', 'the largest unit at each vertex',
           [int(v) for v in att['imt1']] == top)
        itp = [(2 if v in between else 0) + (10 if v in outside else 0)
               for v in range(len(X))]
        bad = sum(int(a) != b for a, b in zip(att['itp1'], itp))
        ck('itp1', '%d wrong' % bad, bad == 0)

        # report
        n, vol, went, pct, warn = report(self.text, 'mo_' + name)
        ck('report: tets, vertices', n,
           n == [len(T0), len(T), len(X0), len(X)])
        want = {u: (v0[u], v1.get(u, 0.0)) for u in v0
                if not close(v0[u], v1.get(u, 0.0), 1e-9)}
        ck('report: units that changed', sorted(vol),
           sorted(vol) == sorted(want) and
           all(close(vol[u][k], want[u][k], 1e-5)
               for u in want for k in (0, 1)))
        net = {u: vol[u][1] - vol[u][0] for u in vol}
        for (u, w), v in went.items():
            net[u] = net.get(u, 0.0) + v
            net[w] = net.get(w, 0.0) - v
        ck('report: what went', ', '.join('%d -> %d: %.6g' % (k + (v,))
                                          for k, v in sorted(went.items()))
           or 'nothing', all(abs(v) < 1e-3 for v in net.values()) and
           bool(went) == bool(want))
        ck('report: percent of what a unit had', len(pct),
           len(pct) == len(went) and
           all(z == u and abs(p - 100 * went[u, w] / v0[u]) < 0.006
               for u, w, p, z in pct))
        ck('WARNING lines', len(warn), len(warn) == warnings)
        return X, T, U


class OldFaces:
    """The triangles (2D: edges) between two units of a model, to ask
    whether a point is on one of them."""

    def __init__(self, X, tris):
        self.t, self.e = [], []
        for f in tris:
            if len(f) == 2:
                self.e.append((X[f[0]], X[f[1]]))
                continue
            a, b, c = (X[v] for v in f)
            n = C.cross(C.sub(b, a), C.sub(c, a))
            s = math.sqrt(C.dot(n, n))
            if s > 1e-12:
                self.t.append((a, b, c, tuple(v / s for v in n)))

    def on(self, p, eps=1e-7):
        """p is in one of the triangles (or on its side)"""
        for a, b in self.e:
            d, q = C.sub(b, a), C.sub(p, a)
            s = C.dot(q, d) / C.dot(d, d)
            r = C.sub(q, tuple(s * v for v in d))
            if -eps < s < 1 + eps and C.dot(r, r) < eps * eps:
                return True
        for a, b, c, n in self.t:
            if abs(C.dot(C.sub(p, a), n)) > eps:
                continue
            if all(C.dot(C.cross(C.sub(r, q), C.sub(p, q)), n) > -eps
                   for q, r in ((a, b), (b, c), (c, a))):
                return True
        return False


# ---- the cases, with the answers by hand. The models are 2 wide (y) and
# 8 long (x); the layer of "wedge" is 0.1 x thick, so what is thin of it,
# up to a wall at x, has the volume 0.1 x^2.

def at_x(x):
    """the wall at x"""
    return lambda p: p[0] - x


def wedge_volumes(x, to, units=(1, 2, 3)):
    """The volumes of the three units when the layer goes to unit to as
    far as x."""
    v = dict(zip(units, (16.0, 6.4, 25.6)))
    v[units[1]] -= 0.1 * x * x
    v[to] += 0.1 * x * x
    return v


def co01(j):
    """a wedge"""
    x = wall(0.1)
    j.mesh('wedge', 'out', [at_x(x)], wedge_volumes(x, 3))


def co02(j):
    """over"""
    for name, over in (('o12', 1.2), ('o20', 2.0)):
        x = wall(0.1, over=over)
        j.mesh('wedge', name, [at_x(x)], wedge_volumes(x, 3),
               part='over %g: ' % over)


def co03(j):
    """prefer"""
    x = wall(0.1)
    for name, to, warn in (('p1', 1, 0), ('p13', 1, 0), ('p31', 3, 0),
                           ('p92', 3, 1)):
        j.mesh('wedge', name, [at_x(x)], wedge_volumes(x, to), warn,
               part='%s: ' % ', '.join(name[1:]))


def co04(j):
    """nothing to do"""
    X, T, U = j.mesh('even', 'out', [], {1: 16, 2: 3.2, 3: 28.8})
    _, T0, U0 = MODELS['even']()
    j.ck('the tets', 'the same, in the same order',
         [tuple(t) for t in T0] == T and U0 == U)
    j.ck('it says', 'nothing to do', 'nothing to do' in j.text)


def co05(j):
    """gone. (Both sides are the same: the lower number.)"""
    j.mesh('even', 'out', [], {1: 19.2, 3: 28.8})
    j.ck('it says', 'gone', '     gone' in j.text)


def co06(j):
    """A stack. All of it goes up: unit 4 has more contact with unit 3,
    and then with unit 2, than unit 1 has."""
    x2, x3 = wall(0.1), wall(0.082, 0.1)
    a, b = 0.1 * x2 ** 2, 0.082 * x3 ** 2
    j.mesh('stack', 'out', [at_x(x2), at_x(x3)],
           {1: 16, 2: 6.4 - a, 3: 5.248 - b, 4: 36.352 + a + b})


def back(shift=(0.0, 0.0, 0.0)):
    """The wall at x of the model before it was turned: the distance along
    the turned x direction."""
    move = C.turn(30, 40)
    n = C.sub(move((1, 0, 0)), move((0, 0, 0)))
    x = wall(0.1)
    return lambda p: C.dot(C.sub(p, shift), n) - x


def co07(j):
    """turned, and far away"""
    x = wall(0.1)
    j.mesh('tilted', 'tilt', [back()], wedge_volumes(x, 3), part='turned: ')
    j.mesh('utm', 'far', [back((498000.0, 3967000.0, 1800.0))],
           wedge_volumes(x, 3), part='UTM: ')


def co08(j):
    """children"""
    m = re.search(r'\n itp1 +\d+ +(\d+) +\d+ +(\d+)', j.text)
    n = len(MODELS['wedge']()[0])
    j.ck('vertices after settets', '%s, %d without children'
         % (m.group(2), n), int(m.group(2)) > n and int(m.group(1)) == 41)
    co01(j)


def co09(j):
    """A quarter. Of the thin layer's surface (its two sides and a rim)
    unit 4 has 40% or 60% of the upper side: under and over a quarter."""
    j.mesh('under40', 'u40', [], {1: 19.2, 4: 11.52, 3: 17.28},
           part='4 has 40%: ')
    j.mesh('under60', 'u60', [], {1: 16, 4: 17.28 + 3.2, 3: 11.52},
           part='4 has 60%: ')


def co10(j):
    """Islands: 8 x 0.3^3 = 0.216 is over 0.125 and under 0.25."""
    j.mesh('blocks', 'out', [], {1: 47.75, 5: 0.25})


def co11(j):
    """errors"""
    said = re.findall(r'\n(ERROR condition[^\n]*)', j.text)
    j.ck('ERROR lines of condition', '%d of %d commands'
         % (len(said), len(ERRORS)), len(said) == len(ERRORS))
    for (cmd, want), got in zip(ERRORS, said):
        j.ck(cmd.replace('condition / thin_units / ', '... '),
             got.strip(), got.startswith(want))
    j.ck('commands with an error', j.text.count('error in command'),
         j.text.count('error in command') == len(ERRORS))
    co01(j)


def co12(j):
    """The whole way. Where the walls are, and who takes what, is not
    computed by hand here: plc_check answers."""
    fit = re.findall(r'\n  (NOT fit to mesh|Fit to mesh)', j.text)
    j.ck('plc_check before, after', fit,
         fit == ['NOT fit to mesh', 'Fit to mesh'])
    j.ck('PROBLEM lines', j.text.count('PROBLEM'),
         j.text.count('PROBLEM') == 0)
    X0, T0, U0 = MODELS['crossed']()
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co12_out.inp'))
    j.shown.append(('out', (X0, T0, U0), (X, T, U)))
    v0, v1 = C.volumes(X0, T0, U0), C.volumes(X, T, U)
    j.ck('total volume', '%.9g, was %.9g' % (sum(v1.values()),
                                             sum(v0.values())),
         close(sum(v0.values()), sum(v1.values())))
    j.ck('smallest tet', '%.1e' % min(C.volume(X, t) for t in T),
         all(C.volume(X, t) > 0 for t in T))
    j.ck('tets on a face', 'at most 2',
         max(map(len, C.faces(T).values())) == 2)


def co14(j):
    """The wedge's cut goes on through the layer on top of it: that one
    is thin all over, and goes to unit 1 as far as the wedge does."""
    x = wall(0.1)
    j.mesh('carried', 'out', [at_x(x)],
           {1: 16 + 0.1 * x * x + 0.4 * x, 2: 6.4 - 0.1 * x * x +
            0.4 * (8 - x), 4: 38.4})


# too much to do by hand: what the command gave on Dec 30, 2026 (LaGriT on
# Linux). Vertices, tets, each unit's volume
HILLS = {
    'out': (3625, 17269,
            {1: 94.5, 2: 37.07492345, 3: 66.09742929,
             5: 9.401796541, 6: 11.54476768, 8: 137.3834752}),
    'pre': (3680, 17586,
            {1: 100.4220109, 2: 35.40357981, 3: 63.72635822,
             5: 8.905893817, 6: 6.481525971, 8: 141.0630235}),
    'thick': (4200, 20295,
              {1: 109.9362558, 2: 25.88933485, 3: 36.8764075,
               8: 183.300394})}


def co15(j):
    """hills"""
    X0, T0, U0 = MODELS['hills']()
    for name, (nv, nt, vol) in HILLS.items():
        X, T, U, _ = C.read_avs(os.path.join(j.work, 'co15_%s.inp' % name))
        j.shown.append((name, (X0, T0, U0), (X, T, U)))
        j.ck(name + ': vertices, tets', '%d, %d' % (len(X), len(T)),
             (len(X), len(T)) == (nv, nt))
        v = C.volumes(X, T, U)
        for u in sorted(vol):
            j.ck('%s: volume of unit %d' % (name, u),
                 '%.9g, was %.9g' % (v.get(u, 0.0), vol[u]),
                 close(v.get(u, 0.0), vol[u], 1e-8))
        j.ck(name + ': smallest tet', '%.1e' % min(C.volume(X, t) for t in T),
             all(C.volume(X, t) > 0 for t in T))
        j.ck(name + ': tets on a face', 'at most 2',
             max(map(len, C.faces(T).values())) == 2)
    # the last digit of the coordinates must not decide anything
    for like, name in (('out', 'out'), ('thick', 'thick')):
        got = [C.read_avs(os.path.join(j.work, 'co15_%s%d.inp' % (name, n)))
               for n in (1, 2, 3)]
        got = [(len(q[0]), len(q[1])) for q in got]
        j.ck(like + ', last digits changed, three times: vertices, tets',
             '; '.join('%d, %d' % q for q in got),
             all(q == HILLS[like][:2] for q in got))


def co16(j):
    """The example of the manual page. The layer is 0.05 + 0.1 x thick;
    hextotet / 24 has vertices in the middle of the grid cells, one row of
    them (x = 3.75) so near the wall that the cut goes through it."""
    up = math.cos(math.atan(0.1))
    x = 1.6 * T_MIN / 0.1 / ((1 + up) / 2.0) - 0.5
    X0, T0, U0, _ = C.read_avs(os.path.join(j.work, 'co16_tet.inp'))
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co16_out.inp'))
    j.shown.append(('out', (X0, T0, U0), (X, T, U)))
    new = [p[0] for p in X[len(X0):]]
    j.ck('new vertices', '%d, from x = %.6g to %.6g, by hand %.6g'
         % (len(new), min(new), max(new), x),
         bool(new) and all(abs(p - x) < 1e-7 for p in new))
    v0, v1 = C.volumes(X0, T0, U0), C.volumes(X, T, U)
    lo, hi = (0.1 * w + 0.1 * w * w for w in (3.75, x))
    j.ck('volume from 2 to 3', '%.7g, by hand from %.7g to %.7g'
         % (v0[2] - v1[2], lo, hi), lo < v0[2] - v1[2] < hi and
         close(v0[2] + v0[3], v1[2] + v1[3]))
    j.ck('plc_check', 'Fit to mesh', '\n  Fit to mesh' in j.text)


def co17(j):
    """A layer that pinches out in a stack, 0.12 x - 0.23 thick at the grid
    lines and 0 where that is under pinch. The grid lines are 0.5 apart.
    By hand: the angle at its edge, and the wall, at the grid line 5.5
    (the cut would be at x = 5.46, and goes through near vertices)."""
    def angle(thick):
        """the angle of an edge that rises to thick in one grid cell"""
        return math.degrees(math.atan(thick / 0.5))
    said = [float(v) for v in re.findall(
        r'smallest angle between triangles at a feature line: +([\d.]+)',
        j.text)]
    want = [angle(0.01), angle(0.31), 90 - math.degrees(math.atan(0.12))]
    j.ck('smallest angle: pinch 0, pinch 0.265, condition',
         '%s, by hand %s' % (said, ['%.2f' % a for a in want]),
         len(said) == 3 and
         all(abs(a - b) < 0.006 for a, b in zip(said, want)))
    fit = re.findall(r'\n  (NOT fit to mesh|Fit to mesh)', j.text)
    j.ck('plc_check', fit,
         fit == ['NOT fit to mesh', 'Fit to mesh', 'Fit to mesh'])
    M = {n: C.read_avs(os.path.join(j.work, 'co17_%s.inp' % n))[:3]
         for n in ('zero', 'step', 'out')}
    j.shown += [('pinch 0.265', M['zero'], M['step']),
                ('condition', M['zero'], M['out'])]
    v = C.volumes(*M['out'])[2]
    j.ck('volume of unit 2 after', '%.9g, by hand 2.9' % v, close(v, 2.9))
    X, T, U = M['out']
    low = min(X[t[a]][0] for t, u in zip(T, U) if u == 2 for a in range(4))
    j.ck('unit 2 begins', 'at x = %.6g' % low, close(low, 5.5))


def ends():
    """Where the units 2 and 3 of the waves must be cut, by hand: (unit, x,
    side of it that stays). The thickness of a layer from height a to b is
    (b - a) cos of the slope of b, or of a, or the mean of the two."""
    out = []
    for u in (2, 3):
        def low(x, u=u):
            """its lower side"""
            return wave(u - 1)(x, 0)

        def thick(x, u=u):
            """its thickness"""
            c = [math.cos(math.atan((s(x + .01, 0) - s(x - .01, 0)) / .02))
                 for s in (wave(u - 1), wave(u))]
            return (wave(u)(x, 0) - low(x)) * sum(c) / 2 - 8.0
        x = [i / 100.0 for i in range(1, 20000)]
        out += [(u, a, thick(b) > 0) for a, b in zip(x, x[1:])
                if thick(a) * thick(b) <= 0]
    return out


def shown_ends(X, T, U):
    """Where the units 2 and 3 begin and end: {unit: [x, ...]}. X, T, U:
    triangles, or the side y = 0 of tets"""
    lab = {}
    for f, t in C.faces(T).items():
        if len(t) == 2 and {U[t[0]], U[t[1]]} & {2, 3} and \
                U[t[0]] != U[t[1]]:
            a, b = X[f[0]], X[f[1]]
            # a wall: steeper than any surface of the model
            if abs(b[1] - a[1]) > 2 * abs(b[0] - a[0]):
                lab.setdefault(max(set((U[t[0]], U[t[1]])) & {2, 3}),
                               []).append((a[0] + b[0]) / 2)
    return lab


def co18(j):
    """Layers that pinch out over and under a thick unit whose sides are
    not parallel: all four ends must be cut."""
    fit = re.findall(r'\n  (NOT fit to mesh|Fit to mesh)', j.text)
    j.ck('plc_check before, after', fit,
         fit == ['NOT fit to mesh', 'Fit to mesh'])
    X0, T0, U0 = MODELS['waves']()
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co18_out.inp'))
    j.shown.append(('out', (X0, T0, U0), (X, T, U)))
    v0, v1 = C.volumes(X0, T0, U0), C.volumes(X, T, U)
    j.ck('total volume', '%.9g, was %.9g' % (sum(v1.values()),
                                             sum(v0.values())),
         close(sum(v0.values()), sum(v1.values())))
    j.ck('tets on a face', 'at most 2',
         max(map(len, C.faces(T).values())) == 2)
    for u in (2, 3):
        x = [sum(X[v][0] for v in t) / 4 for t, w in zip(T, U) if w == u]
        for w, a, right in ends():
            if w != u:
                continue
            # no tet of the unit between the cut and the edge it had
            gap = [q for q in x if (a - 12 < q < a - 2.5 if right
                                    else a + 2.5 < q < a + 12)]
            j.ck('unit %d ends at x = %.1f, by hand' % (u, a),
                 '%d tets of it farther than a column beyond' % len(gap),
                 not gap)


def co19(j):
    """The same as a section in 2D."""
    X0, T0, U0 = MODELS['waves2']()
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co19_out.inp'))
    j.shown.append(('out', (X0, T0, U0), (X, T, U)))
    v0, v1 = C.volumes(X0, T0, U0), C.volumes(X, T, U)
    j.ck('total area', '%.9g, was %.9g' % (sum(v1.values()),
                                           sum(v0.values())),
         close(sum(v0.values()), sum(v1.values())))
    j.ck('triangles on an edge', 'at most 2',
         max(map(len, C.faces(T).values())) == 2)
    v3 = C.volumes(*C.read_avs(os.path.join(j.work, 'co18_out.inp'))[:3])
    for u in sorted(v3):
        j.ck('area of unit %d' % u, '%.9g, in 3D (co18) %.9g'
             % (v1[u], v3[u] / WAVE_WIDTH),
             close(v1[u], v3[u] / WAVE_WIDTH, 1e-6))
    walls = sorted(a for q in shown_ends(X, T, U).values() for a in q)
    for u, a, _ in ends():
        near = min(walls, key=lambda q: abs(q - a))
        j.ck('unit %d ends at x = %.1f, by hand' % (u, a),
             'a wall at %.1f' % near, abs(near - a) < 2.5)


def co20(j):
    """The wedge as a section: half its volumes, the same wall."""
    def half(v):
        """the areas"""
        return {u: q / 2 for u, q in v.items()}
    x = wall(0.1)
    j.mesh('wedge2', 'out', [at_x(x)], half(wedge_volumes(x, 3)))
    j.mesh('wedge2', 'p1', [at_x(x)], half(wedge_volumes(x, 1)),
           part='prefer 1: ')
    y = wall(0.1, over=2.0)
    j.mesh('wedge2', 'o20', [at_x(y)], half(wedge_volumes(y, 3)),
           part='over 2: ')

    def turned(p):
        """the wall at x, turned by 30 degrees"""
        return (math.cos(math.pi / 6) * (p[0] - UTM[0]) +
                math.sin(math.pi / 6) * (p[1] - UTM[1])) - x
    j.mesh('turned2', 'far', [turned], half(wedge_volumes(x, 3)),
           part='turned, UTM, half of the triangles clockwise: ')
    j.mesh('down2', 'down', [at_x(x)], half(wedge_volumes(x, 3)),
           part='facing -z: ')
    j.mesh('wedge2', 'kid', [at_x(x)], half(wedge_volumes(x, 3)),
           part='parent and child vertices: ')
    # a separate piece smaller than a square of side 2 x t_min goes: 0.36
    # is over 0.25 and under 0.5
    j.mesh('blocks2', 'isle', [], {1: 23.5, 5: 0.5}, part='islands: ')
    m = re.search(r'Attribute: ndimensions_geom\s+1 +(\d+)', j.text)
    j.ck('ndimensions_geom of a triplane, after', m and m.group(1),
         m and m.group(1) == '2')


def co21(j):
    """Nothing thin may be left on vertical lines, all over the model."""
    j.ck('plc_check', 'Fit to mesh, three times',
         j.text.count('\n  Fit to mesh') == 3 and
         'NOT fit' not in j.text)
    X0, T0, U0 = MODELS['sheets']()
    v0 = C.volumes(X0, T0, U0)
    # thickness and vertical height of the wedge: the mean of what its two
    # sides see
    up = 1 / math.sqrt(1 + 0.07 ** 2 + 0.045 ** 2)
    edge = 1.6 * T_MIN / ((1 + up) / 2)
    for name in ('out', 'p1'):
        X, T, U, _ = C.read_avs(os.path.join(j.work, 'co21_%s.inp' % name))
        j.shown.append((name, (X0, T0, U0), (X, T, U)))
        v = C.volumes(X, T, U)
        j.ck(name + ': units left', sorted(v), sorted(v) == [1, 2])
        j.ck(name + ': total volume', '%.9g' % sum(v.values()),
             close(sum(v.values()), sum(v0.values())))
        cell = {}
        for i, t in enumerate(T):
            c = [sum(X[a][k] for a in t) / 4 for k in (0, 1)]
            cell.setdefault((int(2 * c[0]), int(2 * c[1])), []).append(i)
        wrong, thin, n = [], 1e30, 0
        for a in range(16):
            for b in range(16):
                for x, y in ((a / 2 + 0.11, b / 2 + 0.07),
                             (a / 2 + 0.29, b / 2 + 0.41)):
                    line = C.on_line(X, T, U, cell[a, b], x, y)
                    units = [p[0] for p in line]
                    n += 1
                    thin = min([thin] + [p[2] - p[1] for p in line])
                    # by hand, but for lines so near the cut that it may go
                    # through a vertex beside it (0.3 of an edge)
                    gap = oblique(x, y) - edge
                    if abs(gap) < 0.3 * 0.5 * (0.07 + 0.045):
                        ok = units in ([1], [1, 2])
                    else:
                        ok = units == ([1, 2] if gap > 0 else [1])
                    if not ok:
                        wrong.append((x, y, units))
        j.ck('%s: units on %d vertical lines' % (name, n),
             'as by hand' if not wrong else '%d wrong, as %s' % (
                 len(wrong), wrong[0]), not wrong)
        j.ck(name + ': the thinnest there', '%.4g, t_min %g' % (thin, T_MIN),
             thin >= T_MIN)
        if name == 'out':
            here = len(X), len(T), v
    # the model turned by 35 and 50 degrees, at UTM coordinates
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co21_far.inp'))
    v = C.volumes(X, T, U)
    j.ck('turned: vertices, tets', '%d, %d' % (len(X), len(T)),
         (len(X), len(T)) == here[:2])
    j.ck('turned: volumes', ', '.join('%.9g' % v[u] for u in sorted(v)),
         sorted(v) == [1, 2] and
         all(close(v[u], here[2][u], 1e-7) for u in v))


def co23(j):
    """Nothing thin left where two cuts come close."""
    j.ck('plc_check', 'Fit to mesh',
         j.text.count('\n  Fit to mesh') == 1 and
         'NOT fit' not in j.text)
    v0 = C.volumes(*MODELS['two']())
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co23_out.inp'))
    v = C.volumes(X, T, U)
    j.ck('units left', sorted(v), sorted(v) == [1, 2, 3, 4])
    j.ck('total volume', '%.9g' % sum(v.values()),
         close(sum(v.values()), sum(v0.values())))


def co22(j):
    """The wedge as a section, cells of four triangles: the same wall."""
    x = wall(0.1)
    for name, to in (('out', 3), ('p1', 1)):
        j.mesh('wedge4', name, [at_x(x)],
               {u: q / 2 for u, q in wedge_volumes(x, to).items()},
               part=name + ': ')


def co13(j):
    """replace, and the units' numbers"""
    x = wall(0.1)
    j.mesh('numbers', 'out', [at_x(x)], wedge_volumes(x, 3, (7, 40, 3)))
    X0, T0, U0 = MODELS['numbers']()
    X, T, U, _ = C.read_avs(os.path.join(j.work, 'co13_same.inp'))
    j.ck('mo_tet', 'not changed', T == [tuple(t) for t in T0] and U == U0 and
         all(close(a, b, 1e-15) for p, q in zip(X, X0) for a, b in zip(p, q)))


CASES = {'co01': co01, 'co02': co02, 'co03': co03, 'co04': co04,
         'co05': co05, 'co06': co06, 'co07': co07, 'co08': co08,
         'co09': co09, 'co10': co10, 'co11': co11, 'co12': co12,
         'co13': co13, 'co14': co14, 'co15': co15, 'co16': co16,
         'co17': co17, 'co18': co18, 'co19': co19, 'co20': co20,
         'co21': co21, 'co22': co22,
         'co23': co23}


# ---- the pictures

def section(X, T, U, y):
    """The cut through a tet mesh at y: (unit, polygon in x and z)."""
    for t, u in zip(T, U):
        if len(t) == 3:
            yield u, [X[v][:2] for v in t]
            continue
        s = [X[v][1] - y for v in t]
        if min(s) >= 0 or max(s) <= 0:
            continue
        p = []
        for a in range(4):
            for b in range(a):
                if s[a] * s[b] < 0:
                    w = s[a] / (s[a] - s[b])
                    p.append(tuple(X[t[a]][k] + w * (X[t[b]][k] -
                                                     X[t[a]][k])
                                   for k in (0, 2)))
        c = [sum(q[k] for q in p) / len(p) for k in (0, 1)]
        p.sort(key=lambda q: math.atan2(q[1] - c[1], q[0] - c[0]))
        yield u, p


def picture(path, shown):
    """Before (left) and after (right), cut in the middle: each unit in
    its color."""
    s = Svg(900, 30 + 210 * len(shown))
    s.text(12, 20, 'before', size=14, bold=True)
    s.text(462, 20, 'after', size=14, bold=True)
    for n, (name, before, after) in enumerate(shown):
        units = sorted(set(before[2]))
        lo = [min(p[k] for p in before[0]) for k in range(3)]
        hi = [max(p[k] for p in before[0]) for k in range(3)]
        if len(before[1][0]) == 3:
            lo[2], hi[2] = lo[1], hi[1]
        y = lo[1] + 0.47 * (hi[1] - lo[1])
        f = min(420 / (hi[0] - lo[0]), 180 / (hi[2] - lo[2]))
        for k, m in enumerate((before, after)):
            for u, p in section(*m, y):
                c = COLORS[units.index(u) % len(COLORS)]
                s.polygon([(12 + 450 * k + f * (q[0] - lo[0]),
                            30 + 210 * n + f * (hi[2] - q[1])) for q in p],
                          fill=c, stroke='#66757f', width=0.4)
        if len(shown) > 1:
            s.text(12, 30 + 210 * n + 200, name, size=12)
    s.save(path)


def main(work, logs):
    """Check every case, write the summary page. Returns 1 if one fails."""
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        key, ck, pic = name[:4], Checks(), None
        cmd = '\n'.join(c for c in DECKS[name] if 'condition' in c)
        try:
            with open(os.path.join(work, name + '.out'),
                      errors='replace') as f:
                text = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in text and
               'Program received signal' not in text)
            if key != 'co11':
                ck('ERROR lines', text.count('ERROR'), 'ERROR' not in text)
            j = Judge(key, work, text, ck)
            CASES[key](j)
            pic = key + '.svg'
            picture(os.path.join(logs, pic), j.shown)
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-14s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, pic))
    write_case_page(
        HERE, logs, 'test_condition',
        '<code>condition / thin_units / mo_out / mo_in / t_min, T</code> '
        'cuts off what is thinner than T in a mesh of tets, or of triangles '
        'in 2D, and gives it to its neighbors. The checker looks at every '
        'new mesh with its own code (condlib.py), and has the walls and '
        'volumes by hand. The pictures are cuts through the model, before '
        'and after.', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
