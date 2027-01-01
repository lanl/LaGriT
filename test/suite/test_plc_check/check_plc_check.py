"""check_plc_check.py WORK LOGS: checks test_plc_check's runs.

Python 3 standard library only. Every surface is analyzed again by
plclib.analyze, and what LaGriT printed, the lines, the corners and the
patches must be the same. Some answers are also given here by hand.
Writes the pictures to LOGS and summary.html (../cv_dual_tools).
"""

import math
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import plclib as L  # noqa: E402
from plclib import C  # noqa: E402
from pagekit import read_cases, write_case_page  # noqa: E402
from svgdraw import Svg, Projector  # noqa: E402
from tricross import crossing  # noqa: E402

NSHOW = 3      # places printed for each kind of problem


# ---- what LaGriT printed

def reports(text):
    """Every plc_check report in a LaGriT output, as a dictionary."""
    out = []
    # (with mode / verbose / on: the numbers, then the short report)
    for blk in re.split(r'\nplc_check: the surface (?=\S+\n)', text)[1:]:
        blk = blk.split('COMPUTE plc_check: Done')[0]
        k = blk.find('\n  no flat or double triangles')
        blk, short = blk[:k], blk[k:]
        assert k > 0 and ('RESULT: GOOD' in short) == (
            'PROBLEM: ' not in blk and 'NOT fit to mesh' not in blk), short
        whole = short
        blk = '\n'.join(x.rstrip() for x in blk.split('\n'))
        r = {'text': blk, 'short': whole, 'n': {}, 'at': {}, 'mat': {},
             'problems': re.findall(r'^  PROBLEM: (.*)$', blk, re.M),
             # with t_min and places too thin the last line says so (never
             # "NOT fit to mesh" and then "no problem found")
             'fine': 'no problem found' in blk or
                     'no problem in the surfaces themselves' in blk,
             'agree': ('  NOT fit to mesh.' in blk) !=
                      ('no problem found' in blk)}
        key = None
        for ln in blk.split('\n'):
            m = re.match(r'^    ([a-z][a-z ]+): (\d+)$', ln)
            if m:
                key = m[1]
                r['n'][key] = int(m[2])
                r['at'][key] = []
                continue
            m = re.match(r'^      at(.{42}), (\w+) (\d+)(?: and (\d+))?$',
                         ln)
            if m:
                p = [float(m[1][14 * k:14 * k + 14]) for k in range(3)]
                ids = [int(x) - 1 for x in m.groups()[2:] if x]
                r['at'].setdefault(key, []).append((p, ids))
                continue
            m = re.match(r'^ +(\d+)  +(not closed|\S+E\S+) +(\d+)'
                         r'(   inside out)?$', ln)
            if m:
                r['mat'][int(m[1])] = (m[2], int(m[3]), bool(m[4]))
            m = re.match(r'^    on two triangles: (\d+), on one: (\d+), on '
                         r'three or more: (\d+)$', ln)
            if m:
                r['edges'] = tuple(int(x) for x in m.groups())
            m = re.match(r'^    patches: (\d+), feature lines: (\d+) \((\d+) '
                         r'edges\), corners: (\d+)$', ln)
            if m:
                r['found'] = tuple(int(x) for x in m.groups())
                key = 'found'
            m = re.match(r'^    places that are too close: (\d+), +(\S+) % of '
                         r'the surface$', ln)
            if m:
                r['close'] = int(m[1]), float(m[2])
                key = 'close'
            m = re.match(r'^      at(.{42}), (gap|length) *(\S+)$', ln)
            if m:
                r['at'].setdefault(key, []).append((
                    [float(m[1][14 * k:14 * k + 14]) for k in range(3)],
                    float(m[3])))
                continue
            m = re.match(r'^        (surface|line)( \S+)? to (surface|line)'
                         r'( \S+)?, area *(\S+?)(?:, open at *(\S+) deg)?$',
                         ln)
            if m:
                r.setdefault('between', []).append((
                    m[1] + (m[2] or ''), m[3] + (m[4] or ''), float(m[5]),
                    float(m[6]) if m[6] else None))
            if 'it to mesh.' in ln or 'fit to mesh.' in ln:
                r['fit'] = ln.strip() == 'Fit to mesh.'
            m = re.search(r'at a feature line: *(\S+) degrees', ln)
            if m:
                r['angle'] = float(m[1])
                key = 'angle'
        out.append(r)
    return out


class Checks:
    def __init__(self):
        self.rows = []

    def __call__(self, what, value, ok):
        self.rows.append((what, str(value), 'PASS' if ok else 'FAIL'))


def surface(work, name):
    P, T, _, A = C.read_avs(os.path.join(work, name))
    c = [[int(x) for x in A[k]] if k in A else None
         for k in ('itetclr0', 'itetclr1')]
    return P, T, c[0], c[1], A


def read_if(work, name):
    """An AVS file, or an empty one: dump / avs writes no file for a mesh
    object with nothing in it."""
    p = os.path.join(work, name)
    return C.read_avs(p) if os.path.exists(p) else ([], [], {}, {})


def places_ok(r, key, want, P, n):
    """The places printed after key: as many as there should be, each
    one of the edges want (or None), where it says."""
    at = r['at'].get(key, [])
    ok = len(at) == min(n, NSHOW)
    for p, ids in at:
        if want is not None:
            ok &= tuple(sorted(ids)) in want
        q = [sum(P[v][k] for v in ids) / len(ids) for k in range(3)]
        ok &= all(abs(a - b) <= 1e-6 * max(1.0, abs(b))
                  for a, b in zip(p, q))
    return ok


def cross(ck, tag, r, P, T):
    """The pairs of triangles that cross or touch: how many, and the first
    places, against every pair tested in exact fractions"""
    k = 'pairs of triangles that cross or touch'
    want = crossing(P, T)
    ok = r['n'][k] == len(want) and len(r['at'][k]) == min(NSHOW, len(want))
    size = max(max(c) - min(c) for c in zip(*P))
    for p, e in r['at'][k]:
        ok &= tuple(e) in want and all(
            C.d_tri(p, *(P[v] for v in T[t])) < 1e-6 * max(
                size, max(abs(x) for x in p)) for t in e)
    m = re.search(r'\n  triangles that cross or touch: (\d+) pairs +(OK|LOOK)'
                  r'\n', r['short'])
    ck(tag + 'triangles that cross or touch', '%s %s' % m.groups(),
       ok and int(m[1]) == len(want) and (m[2] == 'OK') == (not want))
    return want


def compare(ck, tag, r, work, name, angle=30.0):
    """The report r on the surface name.inp, and its lines, corners and
    patches, against the checker's own analysis (returned)."""
    P, T, c0, c1, _ = surface(work, name + '.inp')
    a = L.analyze(P, T, c0, c1, angle)
    n = r['n']
    ck(tag + 'zero area, twice, same place, unused', '%d, %d, %d, %d' % (
        n['triangles of zero area'], n['triangles that are there twice'],
        n['vertices at the same place as another'],
        n['vertices on no triangle']),
       (n['triangles of zero area'], n['triangles that are there twice'],
        n['vertices at the same place as another'],
        n['vertices on no triangle']) ==
       (a['flat'], a['twice'], a['same'], a['unused']))
    ck(tag + 'edges on 2, 1, 3 or more triangles', '%d, %d, %d' % r['edges'],
       r['edges'] == a['edges'])
    ck(tag + 'open edges, and where', n['open edges'],
       n['open edges'] == len(a['open']) and
       places_ok(r, 'open edges', a['open'], P, len(a['open'])))
    if c0 is None:
        k = 'edges whose two triangles are turned against each other'
        ck(tag + 'edges turned against each other, and where', n[k],
           n[k] == len(a['against']) and not r['mat'] and
           places_ok(r, k, a['against'], P, len(a['against'])) and
           'not checked' in r['text'])
    else:
        k = 'edges where the materials do not agree'
        ck(tag + 'edges that do not agree, and where', n[k],
           n[k] == len(a['disagree']) and
           places_ok(r, k, a['disagree'], P, len(a['disagree'])))
        ok = sorted(r['mat']) == sorted(a['nopen'])
        for m, (v, o, inside) in r['mat'].items():
            ok &= o == a['nopen'].get(m)
            if o:
                ok &= v == 'not closed'
            else:
                ok &= abs(float(v) - a['vol'][m]) <= 1e-7 * abs(a['vol'][m])
                ok &= inside == (a['vol'][m] < 0)
        ck(tag + 'materials: volume, open edges', len(r['mat']), ok)
    a['cross'] = cross(ck, tag, r, P, T)
    nl = len(set(a['line'].values()))
    ck(tag + 'patches, lines, feature edges, corners',
       '%d, %d, %d, %d' % r['found'],
       r['found'] == (len(set(a['patch'])), nl, len(a['feat']),
                      len(a['corners'])))
    if a['feat']:
        low = min(x for _, x in a['feat'].values())
        e = [tuple(sorted(i)) for _, i in r['at'].get('angle', [])]
        ck(tag + 'smallest angle', r['angle'],
           abs(r['angle'] - low) < 0.006 and len(e) == 1 and
           abs(a['feat'][e[0]][1] - low) < 1e-6)
        # the line in the short report: a NOTE under 10 degrees, with the two
        # triangles, and the result is GOOD with a note
        m = re.search(r'\n  smallest angle between two triangles: (\S+) '
                      r'degrees +(OK|NOTE)\n(?: +at .*triangles (\d+) and '
                      r'(\d+)\n)?', r['short'])
        if low < 180 and not a['flat']:
            e = set()
            if m[2] == 'NOTE':
                e = set(T[int(m[3]) - 1]) & set(T[int(m[4]) - 1])
            ck(tag + 'short report', '%s %s' % m.groups()[:2],
               abs(float(m[1]) - low) < 0.006 * max(low, 0.1) and
               (m[2] == 'NOTE') == (low < 10) == ('with 1 note' in r['short']
                                                 or bool(r['problems'] and
                                                         low < 10)) and
               (low >= 10 or
                a['feat'].get(tuple(sorted(e)), (0, low))[1] - low < 1e-6))
    # the kinds of problem
    want = [t for t, k in (
        ('triangles of zero area', a['flat']),
        ('triangles that are there twice', a['twice']),
        ('separate vertices at the same place', a['same']),
        ('vertices on no triangle', a['unused']),
        ('open edges', a['open']),
        ('triangles turned both ways', a['against']),
        ('materials that do not agree', a['disagree']),
        ('materials turned inside out',
         any(x < 0 and not a['nopen'][m] for m, x in a['vol'].items())),
        ('triangles that cross or touch', a['cross']),
        ) if k]
    ck(tag + 'problems', '; '.join(r['problems']) or 'none',
       r['problems'] == want and r['fine'] == (not want))

    # mo_lines: by the places of its vertices (those at the same place
    # as another cannot be told apart: the smaller number stands for both)
    first = {}
    for i, p in enumerate(P):
        first.setdefault(p, i)
    Q, S, _, X = read_if(work, name + '_lines.inp')
    ok = len(S) == len(a['feat'])
    got = {}
    for k, (i, j) in enumerate(S):
        e = tuple(sorted((first[Q[i]], first[Q[j]])))
        got.setdefault(e, []).append((X['nfacets'][k], X['min_angle'][k],
                                      X['id_line'][k]))
    ref = {}
    for (i, j), (m, x) in a['feat'].items():
        e = tuple(sorted((first[P[i]], first[P[j]])))
        ref.setdefault(e, []).append((m, x, a['line'][i, j]))
    ok &= set(got) == set(ref)
    worst, ids = 0.0, [[], []]
    if ok:
        for e in ref:
            for u, v in zip(sorted(ref[e]), sorted(got[e])):
                ok &= u[0] == v[0]
                worst = max(worst, abs(u[1] - v[1]))
                ids[0].append(u[2])
                ids[1].append(v[2])
    ck(tag + 'lines: vertices, nfacets, min_angle, id_line',
       '%d, largest difference %.0e' % (len(S), worst),
       ok and worst < 1e-5 and L.same_groups(*ids) and
       (not S or len(Q) == len({v for e in a['feat'] for v in e})))
    Q, _, Y, _ = read_if(work, name + '_corners.inp')
    ck(tag + 'corners: place, nlines', len(Q),
       sorted((P[v], k) for v, k in a['corners'].items()) ==
       sorted(zip(Q, Y.get('nlines', []))))
    A = surface(work, name + '_out.inp')[4]
    ck(tag + 'patch of each triangle', len(A['ipatch']),
       L.same_groups(A['ipatch'], a['patch']) and
       set(A['ipatch']) == set(range(1, 1 + len(set(a['patch'])))))
    return a


# ---- the cases. Each returns what its pictures show: (surface, analysis)

def many(*names, by_hand=None):
    """A case of whole surfaces: names of (surface, angle)."""
    def f(ck, work, R):
        ck('reports', len(R), len(R) == len(names))
        out = []
        for (n, ang), r in zip(names, R):
            tag = '' if len(names) == 1 else n.split('_', 1)[1] + ': '
            out.append((n, compare(ck, tag, r, work, n, ang)))
        if by_hand:
            by_hand(ck, R)
        return out
    return f


def hand01(ck, R):
    ck('by hand: patches, lines, edges, corners', '6, 12, 36, 8',
       R[0]['found'] == (6, 12, 36, 8) and R[0]['angle'] == 90.0)


def hand02(ck, R):
    ck('by hand: volumes', '13.5, 21.5, 1',
       [float(R[0]['mat'][m][0]) for m in (1, 2, 3)] == [13.5, 21.5, 1.0])


def hand03(ck, R):
    ck('by hand: patches, lines, corners', '3, 2, 0 and 1, 0, 0',
       R[0]['found'] == (3, 2, 48, 0) and R[1]['found'] == (1, 0, 0, 0))


def hand04(ck, R):
    # 12 sides: 2 smooth rims; then every side line. 10 sides: every
    # side line; then only the rims, with a corner at each bend
    ck('by hand: patches, lines, corners', 'four times',
       [(r['found'][0], r['found'][1], r['found'][3]) for r in R] ==
       [(3, 2, 0), (14, 36, 24), (12, 30, 20), (3, 20, 20)])


def hand06(ck, R):
    k = 'edges where the materials do not agree'
    ck('by hand: swapped', '3 edges, nothing open',
       R[0]['n'][k] == 3 and R[0]['n']['open edges'] == 0)
    ck('by hand: inside out', 'all three',
       all(x[2] for x in R[2]['mat'].values()) and len(R[2]['mat']) == 3)


def hand07(ck, R):
    k = ['triangles of zero area', 'triangles that are there twice',
         'vertices at the same place as another', 'vertices on no triangle']
    ck('by hand: one kind each', '1, 1, 24, 2',
       [r['n'][x] for r, x in zip(R, k)] == [1, 1, 24, 2])


def pc08(ck, work, R):
    a = compare(ck, '', R[0], work, 'pc08')
    with open(os.path.join(work, 'pc02_fault.out')) as f:
        r2 = reports(f.read())[0]
    ck('as pc02: counts, angle', 'the same', R[0]['found'] == r2['found'] and
       R[0]['angle'] == r2['angle'] and R[0]['edges'] == r2['edges'])
    ck('as pc02: volumes', 'the same', all(
        abs(float(x[0]) - float(r2['mat'][m][0])) < 1e-6
        for m, x in R[0]['mat'].items()))
    return [('pc08', a)]


def pc10(ck, work, R):
    def text(n):
        with open(os.path.join(work, n)) as f:
            return f.read()
    ck('reports', len(R), len(R) == 6)
    cut = [r['text'].split('no problem found')[0] for r in R]
    ck('the same report every time', 'yes', len(set(cut)) == 1)
    ck('any order: lines, corners', 'the same files',
       text('pc10_lines1.inp') == text('pc10_lines2.inp') and
       text('pc10_corners1.inp') == text('pc10_corners2.inp'))
    ck('no patch: the surface', 'unchanged',
       text('pc10_before.inp') == text('pc10_after.inp'))
    P, T, c0, c1, A = surface(work, 'pc10_out.inp')
    a = L.analyze(P, T, c0, c1)
    # itetclr is the material column of an AVS file
    with open(os.path.join(work, 'pc10_out.inp')) as f:
        rows = f.read().split('\n')[1 + len(P):1 + len(P) + len(T)]
    clr = [int(x.split()[1]) for x in rows]
    ck('patch, ip and patch, itetclr', '%d patches' % max(clr),
       L.same_groups(clr, a['patch']) and clr == [int(x) for x in A['ip']])
    ck('current mesh object', 'other', text('pc10_options.out').count(
        'The current-mesh-object(CMO) is: other') == 2)
    return [('pc10', a)]


MESSAGES = [
    'mo_plc is needed', 'mo_plc must be a mesh object name',
    'no mesh object nosuch', 'empty has no triangles',
    'hex must be triangles only', 'quad must be triangles only',
    'not an option: edges', 'a number where a keyword',
    'lines needs a name', 'lines needs a name',
    'lines or corners would replace plc', 'lines and corners need two names',
    'sharp_angle needs degrees', 'sharp_angle needs degrees',
    'sharp_angle needs degrees', 'patch would write over itet',
    'xic is there already', 't_min needs a distance',
    't_min needs a distance', 'thin needs t_min', 'thin needs a name',
    'thin needs a name of its own', 'h_ceiling needs a size',
    'h_ceiling needs a size', 'ball_size needs h_ceiling',
    'ball_size needs a name', 'itetclr is there already',
    'patch and ball_size need two names', 'sharp_angle can be up to 50',
    'h_floor needs a size', 'h_floor needs h_ceiling',
    'h_floor needs h_ceiling']


def pc11(ck, work, R):
    with open(os.path.join(work, 'pc11_errors.out')) as f:
        got = re.findall(r'^ERROR compute / plc_check: (.*?) *$', f.read(),
                         re.M)
    ck('ERROR lines', len(got), len(got) == len(MESSAGES))
    for g, m in zip(got, MESSAGES):
        ck(m, 'printed', m in g)
    ck('the correct command after them', 'works',
       len(R) == 1 and R[0]['fine'])
    P, T, c0, c1, _ = surface(work, 'pc10.inp')
    return [('pc10', L.analyze(P, T, c0, c1))]


SHORT = 'feature lines that are too short'


def area(P, T):
    """The area of the whole surface."""
    return sum(math.sqrt(C.dot(n, n)) / 2 for n in (
        C.cross(C.sub(P[t[1]], P[t[0]]), C.sub(P[t[2]], P[t[0]])) for t in T))


def thin(ck, work, name, r, tmin, places, bad, short, gap, tol):
    """The answer of t_min for the surface name against the one by hand:
    how many places, the area bad that is too close (within the part tol of
    it), how many short lines, the smallest gap. And the points of thin."""
    P, T, c0, c1, _ = surface(work, name + '.inp')
    tag, whole = name.split('_', 1)[1] + ': ', area(P, T)
    ck(tag + 'places, short lines', '%d, %d' % (r['close'][0], r['n'][SHORT]),
       (r['close'][0], r['n'][SHORT]) == (places, short))
    got = r['close'][1] / 100 * whole
    ck(tag + 'area too close, by hand %.4f' % bad, '%.4f' % got,
       abs(got - bad) <= tol * bad + 1e-5 * whole)
    ck(tag + 'verdict', 'fit' if r['fit'] else 'not fit',
       r['fit'] == (places + short == 0) and
       r['fine'] and r['agree'])
    X, _, A, _ = read_if(work, name + '_thin.inp')
    g = [q for q, i in zip(A.get('gap', []), A.get('id_place', [])) if i]
    ck(tag + 'thin: points, places, area, short lines', len(X),
       len({i for i in A.get('id_place', []) if i}) == places and
       len(X) - len(g) == short and
       abs(sum(A.get('surf_area', [])) - got) <= 2e-5 * whole and
       all(0 <= q < tmin for q in A.get('gap', [])))
    if gap is not None:
        at = r['at']['close']
        ck(tag + 'smallest gap, by hand %.4g' % gap, '%.6g' % min(g),
           gap * (1 - 1e-6) <= min(g) <= gap * (1 + 1e-6) and
           abs(min(q for _, q in at) - gap) < 0.006 * gap)
    return name, L.analyze(P, T, c0, c1)


def pc13(ck, work, R):
    s = math.sin(math.radians(14))
    side = 6.0 * 20 * 2 * math.sin(math.pi / 20)    # the tube's side
    # the layer: both its sides, and the walls under and over it up to t_min
    # from its other side; its four upright edges are short
    out = [thin(ck, work, 'pc13_' + n, r, t, *w) for (n, t, *w), r in zip((
        ('layer_a', 0.2, 1, 2.0 + 8 * 0.1, 4, 0.1, 0.03),
        ('layer_b', 0.1001, 1, 2.0, 4, 0.1, 1e-6),
        ('layer_c', 0.0999, 0, 0.0, 0, None, 0),
        # up to where the gap is t_min, on both faces
        ('wedge_14', 0.1, 1, 2 * 1.5 * 0.1 / s, 0, None, 0.03),
        ('wedge_16', 0.1, 0, 0.0, 0, None, 0),
        ('tube_a', 1.5, 0, 0.0, 0, None, 0),
        ('tube_b', 2.1, 1, side, 0, None, 1e-6),
        ('tube_c', 2.1, 1, side, 0, None, 1e-6),
        # nothing is too close, but its two lines are short
        ('pillow', 0.3, 0, 0.0, 2, None, 0)), R)]
    ck('layer_a: between', '%s to %s' % R[0]['between'][0][:2],
       R[0]['between'][0][:2] == ('surface 1|2', 'surface 2|3'))
    ck('wedge_14: opens at', R[3]['between'][0][3],
       abs(R[3]['between'][0][3] - 14) < 0.01)
    return [out[k] for k in (0, 3, 6, 8)]


def pc14(ck, work, R):
    # t_min 0.3, and two gaps of 0.25. The block under the top: its top (1),
    # the model's top over it and around it out to w, the upper 0.05 of its
    # sides. The fault: a strip w wide along the edge of both halves of the
    # interface, 3 long. The strip between them is 0.25 high: 2 short lines.
    # (Within 5%: the pieces LaGriT tests are up to t_min / 2 wide. With
    # t_min / 4 it is within 3%.)
    w = math.sqrt(0.3 ** 2 - 0.25 ** 2)
    bad = 1 + (1 + 4 * w + math.pi * w * w) + 4 * 0.05 + 2 * 3 * w
    out = [thin(ck, work, 'pc14_' + n, r, 0.3, 2, bad, 2, 0.25, 0.05)
           for n, r in zip(('fault', 'utm', 'plain'), R)]
    ck('fault: the larger place is between',
       '%s to %s' % R[0]['between'][0][:2],
       sorted(R[0]['between'][0][:2]) == ['surface 0|2', 'surface 2|3'])
    ck('utm: as fault', 'the same', R[1]['close'][0] == R[0]['close'][0] and
       abs(R[1]['close'][1] - R[0]['close'][1]) < 0.02)
    ck('plain: no materials named', R[2]['between'][0][0],
       {q for b in R[2]['between'] for q in b[:2]} <= {'surface', 'line'})
    return out[:1]


def pc15(ck, work, R):
    # material: least, 5%, median, 95%, largest
    got = [{int(m[1]): [float(x) for x in m[2].split()] for m in re.finditer(
        r'^ +(\d+)((?:  ?\d\.\d+E[+-]\d+){5})$', r['text'], re.M)} for r in R]
    ck('layers: thickness', got[0], sorted(got[0]) == [1, 2, 3] and all(
        abs(x - w) < 2e-3 for u, w in ((1, 1.0), (2, 0.1), (3, 0.9))
        for x in got[0][u]))
    # the facets lie inside the ball and the tube, up to 2 and 0.3%
    ck('ball: thickness, 2 or a little less', got[1][1],
       all(1.95 < x < 2.001 for x in got[1][1]))
    ck('tube: the same', got[2][1],
       all(1.98 < x < 2.001 for x in got[2][1][1:4]))
    ck('corners only', 'no ball', got[3] == {} and
       'no ball: too few vertices' in R[3]['text'])
    return [('pc15_' + n, compare(ck, n + ': ', r, work, 'pc15_' + n))
            for n, r in zip(('layers', 'ball', 'tube', 'corners'), R)]


def pc17(ck, work, R):
    names = ['pc17_' + n for n in ('through', 'on', 'above', 'side', 'fold')]
    ck('reports', len(R), len(R) == len(names) + 8)
    out = [(n, compare(ck, n.split('_')[1] + ': ', r, work, n))
           for n, r in zip(names, R)]
    k = 'pairs of triangles that cross or touch'
    n = [r['n'][k] for r in R[:5]]
    ck('by hand: only above is OK', ', '.join(map(str, n)),
       [x > 0 for x in n] == [True, True, False, True, True])
    total = 0
    for i, r in enumerate(R[5:]):
        kind = ('grid', 'plane', 'free', 'utm')[i % 4] + str(i)
        P, T = surface(work, 'pc17_%s.inp' % kind)[:2]
        total += len(cross(ck, 'heap ' + kind + ': ', r, P, T))
    ck('pairs in the heaps', total, total > 1000)
    return out


def pc18(ck, work, R, out):
    """h_ceiling and ball_size. The same balls as createpts makes, which ran
    after each check; the rest by hand."""
    names = ('cube', 'plate', 'crack', 'utm', 'lines', 'smooth', 'fold',
             'floor', 'stop', 'plain', 'open')
    ck('reports', len(R), len(R) == len(names))
    got = {}
    for n, r in zip(names, R):
        m = re.search(r'^  balls for cells of h_ceiling ([^:\s,]+)'
                      r'(?:, h_floor \S+)?: (\d+) +'
                      r'(OK|NOTE|LOOK)$', r['short'], re.M)
        q = re.search(r'radius: largest (\S+), half are under (\S+), '
                      r'smallest (\S+)', r['short'])
        got[n] = m and dict(
            h=float(m[1]), n=int(m[2]), word=m[3],
            r=[float(x) for x in q.groups()],
            at=[(int(a), [float(x) for x in b.split()]) for a, b in re.findall(
                r'^ +(\d+)% of them are at(.*)$', r['short'], re.M)],
            floor={float(a): int(b) for a, b in re.findall(
                r'^      with h_floor +(\S+) +(\d+) balls$', r['short'],
                re.M)},
            why=re.findall(r'triangles (\d+) and (\d+) (?:are|have) (\S+) ',
                           r['short']))
    # what createpts said, in the same order
    made = [sum(int(x) for x in m) for m in re.findall(
        r'balls on corners: (\d+), on lines: (\d+), on surfaces: (\d+)',
        out)]
    ck('runs of createpts', len(made), len(made) == 8)
    tags = {}
    for n, k in zip(names[:8], made):
        g = got[n]
        # (on a curved surface, and with h_floor, createpts repairs and adds
        # some)
        ck(n + ': balls, as createpts makes', '%d, %d' % (g['n'], k),
           g['n'] == k or
           n in ('fold', 'floor') and g['n'] <= k < 1.1 * g['n'])
        P, T, _, _, A = surface(work, 'pc18_%s_out.inp' % n)
        t = tags[n] = [float(x) for x in A['size']]
        ck(n + ': ball_size', '%g to %g' % (min(t), max(t)),
           min(t) <= g['r'][2] * 1.005 and min(t) >= g['r'][2] * 0.995 and
           max(t) <= g['h'] * (1 + 1e-12) and
           g['r'][2] <= g['r'][1] <= g['r'][0] <= g['h'])
    ck('cube, plate, prisms: OK', 'no place', all(
        got[n]['word'] == 'OK' and not got[n]['at']
        for n in ('cube', 'plate', 'lines', 'smooth')))
    # the plate is 0.04 thick, and a ball reaches 0.48 of that
    P, T = surface(work, 'pc18_plate_out.inp')[:2]
    mid = [q for t, q in zip(T, tags['plate']) if all(
        P[v][2] in (1.0, 1.04) and 0 < P[v][0] < 1 and 0 < P[v][1] < 1
        for v in t)]
    ck('plate: 0.48 x 0.04 in its middle', mid and max(mid),
       len(mid) == 16 and all(abs(q - 0.0192) < 1e-12 for q in mid))
    # e: what the 7 digits of a place leave open
    for n, o, e in (('crack', (0., 0., 0.), 0.),
                    ('utm', (5e5, 3.6e6, 1024.), 0.5)):
        g = got[n]
        ck(n + ': most balls in the crack', g['at'], g['word'] == 'NOTE' and
           sum(a for a, _ in g['at']) > 80 and all(
               9.5 - e < p[0] - o[0] < 10 + e and
               -e < p[1] - o[1] < 1 + e and
               abs(p[2] - o[2] - 5) < 0.5 for _, p in g['at']))
        # the two sides of the crack: triangles that reach its tip, and lie
        # flat (the walls in front of and behind it do not)
        P, T = surface(work, 'pc18_%s_out.inp' % n)[:2]
        ok = bool(g['why'])
        for a, b, _ in g['why']:
            for i in (int(a) - 1, int(b) - 1):
                Q = [[x - y for x, y in zip(P[v], o)] for v in T[i]]
                ok &= all(q[0] >= 9.5 and abs(q[2] - 5) < 0.02 for q in Q)
        ck(n + ': because its two sides are near', g['why'], ok)
    # the table: two digits of 1/100, 1/30 and 1/10 of h_ceiling
    f = got['crack']['floor']
    ck('crack: balls with h_floor', f, sorted(f) == [0.01, 0.033, 0.1] and
       got['crack']['n'] > f[0.01] > f[0.033] > f[0.1])
    ck('floor: the same with h_floor, 0.033', got['floor']['n'],
       got['floor']['n'] == f[0.033] and got['floor']['r'][2] == 0.033 and
       not got['floor']['floor'])
    ck('plate, fold: a table; cube: nothing to save', 'yes',
       len(got['plate']['floor']) == len(got['fold']['floor']) == 3 and
       not got['cube']['floor'])
    ck('utm: as at 0', '%d, %d balls' % (got['crack']['n'], got['utm']['n']),
       abs(got['crack']['n'] / got['utm']['n'] - 1) < 0.02)
    g = got['fold']
    ck('fold: most balls there', g['at'], g['word'] == 'NOTE' and
       g['at'] and g['at'][0][0] > 50)
    fin = range(len(tags['fold']) - 3, len(tags['fold']) + 1)
    ck('fold: between two of its four triangles', g['why'], g['why'] and all(
        int(v) in fin for v in g['why'][-1][:2]))
    ck('fold: the smallest balls are on it', '%g' % min(tags['fold']),
       min(tags['fold'][-4:]) == min(tags['fold']))
    ck('sides that turn by 36 degrees: lines at 30, not at 40',
       '%d, %d balls' % (got['lines']['n'], got['smooth']['n']),
       got['lines']['n'] > got['smooth']['n'])
    s = R[8]['short']
    ck('stop: createpts would stop', got['stop']['word'],
       got['stop']['word'] == 'LOOK' and
       'RESULT: NOT fit to mesh: createpts would stop' in s and
       re.search(r'createpts stops at  3.0+E\+00', s) and
       'triangles 1 and 2 have ' in s)
    for n, r in zip(names[9:], R[9:]):
        ck(n + ': not counted', 'says so, no ball_size',
           'balls for the cells: not counted' in r['short'] and
           'size' not in surface(work, 'pc18_%s_out.inp' % n)[4])
    return [(n, tags[n], got[n]['h']) for n in names[:8] if n != 'utm']


def hand16(ck, R):
    ck('by hand: angles', '10.1, 9.9, 2', [
        r['angle'] for r in R] == [10.1, 9.9, 2.0])
    ck('by hand: results', 'GOOD, with a note, with a note', [
        'with 1 note' in r['short'] for r in R] == [False, True, True] and
       all('RESULT: GOOD, no problem found' in r['short'] for r in R))


def hand12(ck, R):
    # all 9 vertices: the rims bend sharply everywhere, and v
    ck('by hand: the ridge has a corner at v', '3 patches, 9 corners',
       R[0]['found'][0] == 3 and R[0]['found'][3] == 9)
    ck('by hand: twice', '1 triangle, no open edge',
       R[1]['n']['triangles that are there twice'] == 1 and
       R[1]['n']['open edges'] == 0)


D = 30.0
CHECKS = {
    'pc01': many(('pc01', D), by_hand=hand01),
    'pc02': many(('pc02', D), by_hand=hand02),
    'pc03': many(('pc03_cylinder', D), ('pc03_sphere', D), by_hand=hand03),
    'pc04': many(('pc04_12', D), ('pc04_12b', 29.9), ('pc04_10', D),
                 ('pc04_10b', 40.0), by_hand=hand04),
    'pc05': many(('pc05_outside', D), ('pc05_inside', D)),
    'pc06': many(('pc06_swapped', D), ('pc06_wrong', D),
                 ('pc06_inside_out', D), by_hand=hand06),
    'pc07': many(('pc07_flat', D), ('pc07_twice', D), ('pc07_seam', D),
                 ('pc07_unused', D), by_hand=hand07),
    'pc08': pc08,
    'pc09': many(('pc09_cube', D), ('pc09_turned', D), ('pc09_open', D),
                 ('pc09_contact', D)),
    'pc10': pc10, 'pc11': pc11,
    'pc12': many(('pc12_ridge', D), ('pc12_twice', D), by_hand=hand12),
    'pc13': pc13, 'pc14': pc14, 'pc15': pc15,
    'pc16': many(('pc16_wide', D), ('pc16_narrow', D), ('pc16_crack', D),
                 by_hand=hand16),
    'pc17': pc17}


# ---- the pictures

COLORS = ['#8ecae6', '#ffd166', '#a8dba8', '#f4a6a6', '#c8b6ff', '#ffb77a',
          '#9bd1c9', '#e8c7e0', '#d6d58e', '#b0bec5']


def picture(path, work, title, shown):
    """Side by side, each surface: its triangles by patch, the feature
    lines black, corners as white dots, and what is wrong in red."""
    w = 330 if len(shown) > 1 else 520
    h = 300 if len(shown) > 1 else 400
    cols = min(len(shown), 2)
    rows = (len(shown) + 1) // 2
    s = Svg(20 + w * cols, 40 + (h + 24) * rows)
    s.text(12, 22, title, size=15, bold=True)
    for n, (name, a) in enumerate(shown):
        P, T = surface(work, name + '.inp')[:2]
        x0, y0 = 14 + w * (n % cols), 40 + (h + 24) * (n // cols)
        o = P[0]                      # UTM coordinates: drawn from here
        q = [C.sub(p, o) for p in P]
        used = sorted({v for t in T for v in t} |
                      (set(range(len(P))) if a['unused'] == 2 else set()))
        pr = Projector([q[v] for v in used], x0 + 6, y0 + 26, w - 26, h - 46)
        if len(shown) > 1:
            s.text(x0 + 4, y0 + 12, name.split('_', 1)[-1].replace('_', ' '),
                   size=13, bold=True)

        def far(t):
            """along the view, from the eye (Projector's iso view)"""
            c = [sum(q[v][k] for v in t) / len(t) for k in range(3)]
            u, e = math.radians(35), math.radians(25)
            d = math.sin(u) * c[0] + math.cos(u) * c[1]
            return math.cos(e) * d - math.sin(e) * c[2]
        ids = {p: k for k, p in enumerate(dict.fromkeys(a['patch']))}
        for i in sorted(range(len(T)), key=lambda i: -far(T[i])):
            s.polygon([pr(q[v]) for v in T[i]],
                      fill=COLORS[ids[a['patch'][i]] % len(COLORS)],
                      stroke='#8899a6', width=0.3, opacity=0.55)
        for u, v in a['feat']:
            s.line(*pr(q[u]), *pr(q[v]), color='#111', width=1.3)
        for u, v in [*a['open'], *a['disagree'], *a['against']]:
            s.line(*pr(q[u]), *pr(q[v]), color='#e00000', width=3.4)
        for v in a['corners']:
            s.circle(*pr(q[v]), 3.4, fill='#fff', stroke='#111', width=1.2)
        bad = [t for t in T if a['flat'] and abs(sum(
            x * x for x in C.cross(C.sub(q[t[1]], q[t[0]]),
                                   C.sub(q[t[2]], q[t[0]])))) < 1e-20]
        bad += [T[i] for i in sorted({i for p in a.get('cross', ())
                                      for i in p})]
        seen = set()
        for t in T:
            k = tuple(sorted(t))
            if k in seen:
                bad.append(t)
            seen.add(k)
        for t in bad:
            s.polygon([pr(q[v]) for v in t], fill='#e00000',
                      stroke='#e00000', width=1.2 if a.get('cross') else 3.4,
                      opacity=0.25 if a.get('cross') else 0.6)
        if a['unused'] == 2:
            for v in set(range(len(P))) - {v for t in T for v in t}:
                s.circle(*pr(q[v]), 4.5, fill='#e00000')
        nl = len(set(a['line'].values()))
        s.text(x0 + 4, y0 + h + 4, 'patches %d, lines %d, corners %d' % (
            len(ids), nl, len(a['corners'])), size=12)
    s.save(path)


# how small the balls are, as a part of h_ceiling: down to this, color, text
SIZES = [(1 / 2, '#e3e6ea', 'to 1/2'), (1 / 5, '#fdd9a8', 'to 1/5'),
         (1 / 10, '#fdae61', 'to 1/10'), (1 / 30, '#ee7030', 'to 1/30'),
         (1 / 100, '#c4281c', 'to 1/100'), (0.0, '#5c0016', 'smaller')]


def size_picture(path, work, title, shown):
    """Each surface, its triangles colored by ball_size"""
    w, h = 250, 250
    s = Svg(20 + w * 3, 90 + (h + 24) * 2)
    s.text(12, 22, title, size=15, bold=True)
    s.text(12, 44, 'the smallest ball on each triangle, h_ceiling down',
           size=12)
    for k, (_, c, t) in enumerate(SIZES):
        s.polygon([(290 + 78 * k, 34), (304 + 78 * k, 34), (304 + 78 * k, 46),
                   (290 + 78 * k, 46)], fill=c, stroke='#555', width=0.5)
        s.text(308 + 78 * k, 45, t, size=11)
    for n, (name, tag, hc) in enumerate(shown):
        P, T = surface(work, 'pc18_%s_out.inp' % name)[:2]
        x0, y0 = 14 + w * (n % 3), 60 + (h + 24) * (n // 3)
        pr = Projector(P, x0 + 6, y0 + 26, w - 30, h - 46)
        s.text(x0 + 4, y0 + 12, '%s, h_ceiling %g' % (name, hc), size=13,
               bold=True)
        u, e = math.radians(35), math.radians(25)

        def far(t):
            """along the view, from the eye"""
            c = [sum(P[v][k] for v in t) / len(t) for k in range(3)]
            return math.cos(e) * (math.sin(u) * c[0] + math.cos(u) * c[1]) - \
                math.sin(e) * c[2]
        for i in sorted(range(len(T)), key=lambda i: -far(T[i])):
            c = next(c for a, c, _ in SIZES if tag[i] >= a * hc)
            s.polygon([pr(P[v]) for v in T[i]], fill=c, stroke='#555',
                      width=0.5)
    s.save(path)


TITLES = {
    'pc01': 'pc01: a cube', 'pc02': 'pc02: a fault and a block',
    'pc03': 'pc03: smooth surfaces',
    'pc04': 'pc04: 12 sides at 30 and 29.9 degrees, 10 at 30 and 40',
    'pc05': 'pc05: a triangle missing (red: open edges)',
    'pc06': 'pc06: wrong materials (red: open, or no agreement)',
    'pc07': 'pc07: bad geometry (red)', 'pc08': 'pc08: at UTM coordinates',
    'pc09': 'pc09: no materials (red: turned over, or open)',
    'pc10': 'pc10: the surface of the options',
    'pc11': 'pc11: the surface of the commands that fail',
    'pc12': 'pc12: two rare surfaces',
    'pc13': 'pc13: t_min: a layer, a wedge, a tube, a pillow',
    'pc14': 'pc14: t_min: the fault and the block',
    'pc15': 'pc15: how thick each material is',
    'pc16': 'pc16: small angles between triangles',
    'pc17': 'pc17: triangles that cross or touch (red)',
    'pc18': 'pc18: how small the cells have to be'}


def main(work, logs):
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        key, ck = name[:4], Checks()
        with open(os.path.join(work, name + '.lgi')) as f:
            deck = f.read()
        cmd = '\n'.join(dict.fromkeys(
            x for x in deck.split('\n') if 'plc_check' in x))
        pic = None
        try:
            with open(os.path.join(work, name + '.out'),
                      errors='replace') as f:
                out = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in out and
               'Program received signal' not in out and
               'MMVERIFY' not in out)
            if key != 'pc11':
                ck('ERROR lines', out.count('ERROR'), 'ERROR' not in out)
            path = os.path.join(logs, key + '.svg')
            if key == 'pc18':
                shown = pc18(ck, work, reports(out), out)
                size_picture(path, work, TITLES[key], shown)
            else:
                shown = CHECKS[key](ck, work, reports(out))
                picture(path, work, TITLES[key], shown)
            pic = key + '.svg'
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-18s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, pic))
    write_case_page(
        HERE, logs, 'test_plc_check',
        '<code>compute / plc_check / mo_plc</code> checks a surface of '
        'triangles with materials on its two sides before anyone meshes '
        'from it, and finds its patches, feature lines and corners. The '
        'checker analyzes every surface again with its own code '
        '(plclib.py) and compares everything. In the pictures: patches in '
        'colors, feature lines black, corners white dots, problems red.',
        rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
