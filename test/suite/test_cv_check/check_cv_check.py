"""check_cv_check.py WORK LOGS: checks test_cv_check's runs.

Python 3 standard library only. The numbers LaGriT printed and the
points of mo_bad are compared with known answers (cc01 to cc03) and
with brute force on the dual faces (cc04, cc05, cc10; cvlib.py). Writes the
pictures to LOGS and summary.html (../cv_dual_tools/pagekit.py).
"""

import math
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import cvlib as C  # noqa: E402
from pagekit import read_cases, write_case_page  # noqa: E402
from svgdraw import Svg, ramp, Projector  # noqa: E402

GHOSTS = {'cc04': {4}, 'cc10': {2}}


# ---- what LaGriT printed

def reports(text):
    """Every cv_check report in a LaGriT output, as a dictionary."""
    out = []
    for blk in text.split('cv_check: the control volumes')[1:]:
        blk = blk.split('COMPUTE cv_check: Done')[0]
        # the details end where the short report begins
        whole = blk
        blk = re.split(r'\n  cells  +\d', blk)[0]
        r = {'text': '\n'.join(x.rstrip() for x in blk.split('\n')),
             'pairs': {}, 'vol': {}}
        m = re.search(r'between materials: (\d+), (\d+) of', blk)
        if m:
            r['all'], r['flat'] = int(m[1]), int(m[2])
        for key, name in (('area', 'without the zero-area faces'),
                          ('both', 'with the zero-area faces')):
            m = re.search(name + r': (\d+)\s*\n(.*)\n(.*)\n(.*)', blk)
            if not m:
                continue
            row = [re.findall(r'[-+.\dE]+', re.sub(r'[()%:]', ' ', x))
                   for x in (m[2].split('size')[1], m[3].split('size')[1],
                             m[4].split('largest')[1])]
            r[key] = {'n': int(m[1]),
                      'cell': [float(x) for x in row[0]],
                      'feature': [float(x) for x in row[1]],
                      'dist': [float(x) for x in row[2] if x != '']}
        m = re.search(r'smallest\s+(\S+), median\s+(\S+)', blk)
        if m:
            r['fs'] = (float(m[1]), float(m[2]))
        for m in re.finditer(r'^ *(\d+) and +(\d+)((?: +[\d.]+){8})', blk,
                             re.M):
            r['pairs'][int(m[1]), int(m[2])] = [float(x)
                                                for x in m[3].split()]
        for m in re.finditer(r'^ +(\d+) +(\S+E\S+) +(.*?) *$', blk, re.M):
            r['vol'][int(m[1])] = [m[2]] + m[3].split()
        m = re.search(r'(\w+): (\d+) points, the faces beyond', whole)
        if m:
            r['bad'] = int(m[2])
        out.append(r)
    return out


# ---- the checks: ck(what, value, ok)

class Checks:
    def __init__(self):
        self.rows = []

    def __call__(self, what, value, ok):
        self.rows.append((what, str(value), 'PASS' if ok else 'FAIL'))


def near(a, b, rel=1e-9, tiny=0.0):
    return abs(a - b) <= rel * max(abs(a), abs(b)) + tiny


def brute(work, name, mats, ghost):
    """Every interface face from cv_faces.vtu, measured by brute force:
    (i, j, center, distance, over cell, over feature, zero area)."""
    v = C.read_vtu(os.path.join(work, name + '_faces.vtu'))
    cells = C.read_vtu(os.path.join(work, name + '_cells.vtu'))
    vol = dict(zip(cells['vertex'], cells['volume']))
    P, T, _, lab = C.read_avs(os.path.join(work, name + '.inp'))
    ma = C.read_avs(os.path.join(work, name + '_ma.inp'))[2]
    rmax = C.REACH * C.mean_edge(P, T)
    ball = [math.inf] * len(P)
    for s in ('in', 'out'):
        for k, (t, keep) in enumerate(zip(ma['ma_thick_' + s],
                                          ma['ma_keep_' + s])):
            if keep == 1 and 0 < t < 2 * rmax * 0.999:
                ball[k] = min(ball[k], t / 2)
    c0 = [int(x) for x in lab['itetclr0']]
    c1 = [int(x) for x in lab['itetclr1']]
    fs, lines = C.feature_size(P, T, c0, c1, ball)
    X = v['Points']
    X = [tuple(X[3 * k:3 * k + 3]) for k in range(len(X) // 3)]
    box, dist, out, polys, a = C.boxes(P, T), {}, [], [], 0
    for i, j, b in zip(v['vertex_i'], v['vertex_j'], v['offsets']):
        q, a = v['connectivity'][a:b], b
        if mats[i] == mats[j]:
            continue
        for k in q:
            if k not in dist:
                dist[k] = C.nearest(X[k], P, T, box)
        c = tuple(sum(X[k][m] for k in q) / len(q) for m in range(3))
        # the area: the sum of a fan's cross products
        n = [0.0, 0.0, 0.0]
        for k, l in zip(q[1:], q[2:]):
            w = C.cross(C.sub(X[k], X[q[0]]), C.sub(X[l], X[q[0]]))
            n = [s + t for s, t in zip(n, w)]
        d = max(dist[k] for k in q)
        big = max(abs(vol.get(s, 0.0)) for s in (i, j)
                  if mats[s] not in ghost)
        e = min(range(len(P)), key=lambda s: math.dist(P[s], c))
        out.append((i, j, c, d, d / big ** (1 / 3),
                    d / fs[e] if fs[e] < math.inf else 0.0,
                    0.5 * math.sqrt(C.dot(n, n)) < 1e-12))
        polys.append([X[k] for k in q])
    return out, fs, polys, (P, T, c0, c1, lines)


def compare(ck, r, F, fs, mats, ghost, bad):
    """LaGriT's report r and points bad against the faces F."""
    ck('faces, and those of zero area', '%d, %d' % (r['all'], r['flat']),
       r['all'] == len(F) and r['flat'] == sum(f[6] for f in F))
    for key, G in (('area', [f for f in F if not f[6]]), ('both', F)):
        s = {'area': 'without', 'both': 'with'}[key] + ' zero-area faces'
        for what, k in (('cell', 4), ('feature', 5)):
            n5, p5, n10, p10, worst = r[key][what]
            v = [f[k] for f in G]
            ck('%s, over the %s size: beyond 5%%, 10%%, worst' % (s, what),
               '%d, %d, %.3f' % (n5, n10, worst),
               n5 == sum(x > .05 for x in v) and
               n10 == sum(x > .1 for x in v) and
               abs(p5 - 100 * n5 / len(v)) < 6e-4 and
               abs(p10 - 100 * n10 / len(v)) < 6e-4 and
               abs(worst - max(v)) < 6e-4)
        ck(s + ': largest distance', '%.3e' % r[key]['dist'][0],
           near(r[key]['dist'][0], max(f[3] for f in G), 6e-4))
    v = sorted(x for x in fs if x < math.inf)
    ck('feature size: smallest, median', '%.3e, %.3e' % r['fs'],
       near(r['fs'][0], v[0], 6e-4) and
       near(r['fs'][1], v[len(v) // 2], 6e-4))
    # per pair of materials
    ok = True
    for (a, b), n in r['pairs'].items():
        G = [f for f in F if {mats[f[0]], mats[f[1]]} == {a, b}]
        for k, H in ((0, [f for f in G if not f[6]]), (4, G)):
            v = [f[5] for f in H]
            ok &= n[k:k + 3] == [len(v), sum(x > .05 for x in v),
                                 sum(x > .1 for x in v)]
            ok &= abs(n[k + 3] - max(v)) < 6e-4
    ck('each pair of materials', len(r['pairs']),
       ok and sum(n[4] for n in r['pairs'].values()) == len(F))
    # every bad face, by its two vertices
    want = {(f[0], f[1]): f for f in F if f[5] > 0}
    P, A = bad
    worst, hit = 0.0, 0
    for k, p in enumerate(P):
        f = want.pop((int(A['vertex_i'][k]), int(A['vertex_j'][k])), None)
        if f is None:
            continue
        hit += int(A['zero_area'][k]) == int(f[6])
        size = max(abs(x) for x in f[2]) + 1
        worst = max(worst, math.dist(p, f[2]) / size,
                    *(abs(A[n][k] - x) / max(x, 1e-6) for n, x in
                      (('dist', f[3]), ('rel_cell', f[4]),
                       ('rel_feature', f[5]))))
    ck('points of mo_bad: each face\'s vertices, center, distance, both '
       'ratios, zero area', '%d faces, largest difference %.1e'
       % (hit, worst), hit == len(P) == r['bad'] and not want and
       worst < 1e-7)


def volumes_ok(ck, r, S, V=None):
    """The surface's volumes, and the cells' if V has them."""
    for m, x in sorted(C.volumes(*S[:4]).items()):
        if m not in r['vol']:
            continue
        got = r['vol'][m]
        if 'closed:' in got:        # an open surface holds no volume
            ck('volume of material %d' % m, 'surface not closed',
               m in (1, 3))
            continue
        ok = near(float(got[1]), x, 1e-7)
        if V:
            ok &= near(float(got[0]), V[m], 1e-7)
        rel = (float(got[0]) - float(got[1])) / float(got[1])
        ok &= abs(float(got[2]) - rel) < 0.006 * abs(rel) + 2e-8
        ck('volume of material %d: cells, surface' % m,
           '%s, %s' % (got[0], got[1]), ok)


# ---- the cases

def bad_points(work, name):
    P, _, A, _ = C.read_avs(os.path.join(work, name))
    return P, A


def imt_of(work, name):
    A = C.read_avs(os.path.join(work, name))[2]
    return [None] + [int(x) for x in A['imt1']]


def cc01(ck, work, R):
    small = 0.25 ** (-1 / 3)
    ck('reports', len(R), len(R) == 3)
    for r, s in zip(R, (0.03, 0.07, 0.2)):
        a = r['area']
        ck('moved by %g: faces, over the feature size' % s, '%d, %.3f'
           % (a['n'], a['feature'][4]),
           a['n'] == 72 and r['all'] == 241 and
           abs(a['feature'][4] - s) < 6e-4 and
           a['feature'][0] == (72 if s > .05 else 0) and
           a['feature'][2] == (72 if s > .1 else 0))
        ck('moved by %g: over the cell size, worst' % s, a['cell'][4],
           abs(a['cell'][4] - s * small) < 6e-4)
        # none bad: an empty mesh object, which dump / avs does not write
        f = 'cc01_bad%d.inp' % round(100 * s)
        P, A = [], {'rel_feature': []}
        if os.path.exists(os.path.join(work, f)):
            P, A = bad_points(work, f)
        ck('moved by %g: bad faces' % s, len(P),
           len(P) == r['bad'] == (241 if s > .05 else 0) and
           all(near(x, s, 1e-9) for x in A['rel_feature']))
        ck('moved by %g: volumes' % s, 'not compared',
           len(r['vol']) == 2 and
           all('closed:' in v for v in r['vol'].values()))
    ck('feature size', '%g' % R[0]['fs'][0], R[0]['fs'] == (1.0, 1.0))


def cc02(ck, work, R):
    r = R[0]
    ck('largest distance', r['both']['dist'][0], r['both']['dist'][0] < 1e-12)
    ck('bad faces, threshold 0', r['bad'], r['bad'] == 0)
    ck('feature size: smallest', r['fs'][0], near(r['fs'][0], 0.75, 1e-9))
    for m, x in ((1, 75.0), (2, 50.0)):
        v = r['vol'][m]
        ck('volume of material %d' % m, '%s, %s' % tuple(v[:2]),
           near(float(v[0]), x, 1e-8) and near(float(v[1]), x, 1e-8) and
           abs(float(v[2])) < 1e-13)


def cc03(ck, work, R):
    r = R[0]
    ck('faces with area', r['area']['n'], r['area']['n'] == 216)
    ck('largest distance', r['both']['dist'][0], r['both']['dist'][0] < 1e-12)
    ck('volume', r['vol'][1][0], sorted(r['vol']) == [1] and all(
        near(float(x), 216, 1e-8) for x in r['vol'][1][:2]))
    ck('marked as ghosts', 'both pairs', r['text'].count('   ghost') == 2)
    r = R[1]
    ck('without exclude: materials 4 and 5', 'not in the surface',
       all('not' == r['vol'][m][1] for m in (4, 5)) and
       'ghost' not in r['text'] and (4, 5) in r['pairs'])


def measured(name):
    def f(ck, work, R):
        ghost = GHOSTS.get(name, set())
        mats = imt_of(work, name + '.pts')
        F, fs, polys, S = brute(work, name, mats, ghost)
        compare(ck, R[0], F, fs, mats, ghost,
                bad_points(work, name + '_bad.inp'))
        c = C.read_vtu(os.path.join(work, name + '_cells.vtu'))
        V = {}
        for i, x in zip(c['vertex'], c['volume']):
            V[mats[i]] = V.get(mats[i], 0.0) + x
        volumes_ok(ck, R[0], S, V)
    return f


def cc06(ck, work, R):
    with open(os.path.join(work, 'cc05_fault.out')) as f:
        r5 = reports(f.read())[0]
    r = R[0]
    ck('faces, shares, worst, per material', 'as cc05',
       all(r[k] == r5[k] for k in ('all', 'flat', 'area', 'both', 'pairs')))
    P, A = bad_points(work, 'cc06_bad.inp')
    Q, B = bad_points(work, 'cc05_bad.inp')
    at = {(i, j): k for k, (i, j) in enumerate(zip(B['vertex_i'],
                                                   B['vertex_j']))}
    w = 0.0
    for k, (i, j) in enumerate(zip(A['vertex_i'], A['vertex_j'])):
        m = at.pop((i, j))
        w = max(w, abs(A['rel_feature'][k] - B['rel_feature'][m]),
                abs(A['rel_cell'][k] - B['rel_cell'][m]))
    ck('ratios of the %d faces' % len(P), 'largest difference %.1e' % w,
       w < 1e-6 and not at)
    ok = all(abs(float(r['vol'][m][k]) - float(r5['vol'][m][k])) < 1e-6
             for m in r5['vol'] for k in (0, 1))
    ck('volumes', 'as cc05', ok and len(r['vol']) == 3)


def cc07(ck, work, R):
    ck('half the triangles turned', 'the same report',
       R[0]['text'] == R[1]['text'])
    r = R[2]
    ck('no materials: volumes', 'not compared',
       'no itetclr0 and itetclr1' in r['text'] and not r['vol'])
    ck('no materials: faces, distances, over the cell size', 'the same',
       r['all'] == R[0]['all'] and
       r['both']['cell'] == R[0]['both']['cell'] and
       r['both']['dist'] == R[0]['both']['dist'])


def cc08(ck, work, R):
    def text(n):
        with open(os.path.join(work, n)) as f:
            return f.read()
    ck('either order', 'the same report and points',
       R[0]['text'] == R[1]['text'] and
       text('cc08_bad1.inp') == text('cc08_bad2.inp'))
    for r, n, k in ((R[1], 2, 2), (R[2], 3, 0)):
        P = bad_points(work, 'cc08_bad%d.inp' % n)[0]
        ck('beyond %s' % ('10%' if k else '5%, the default'), len(P),
           len(P) == r['bad'] == r['both']['feature'][k] > 0)
    ck('beyond 10: none', R[3]['bad'], R[3]['bad'] == 0)
    ck('excluded material: no volume line', sorted(R[0]['vol']),
       sorted(R[0]['vol']) == [1, 2])
    for m in ('mo', 'plc'):
        ck('%s unchanged' % m, 'the same file',
           text('cc08_%s_before.inp' % m) == text('cc08_%s_after.inp' % m))
    out = text('cc08_options.out')
    ck('current mesh object, with bad_faces and without', 'other',
       out.count('The current-mesh-object(CMO) is: other') == 2)


MESSAGES = ['mo_mesh and mo_plc are needed'] * 2 + [
    'no mesh object nosuch'] * 2 + [
    'plc must be a tet mesh', 'mo must be triangles only',
    'empty has no triangles', 'not an option: excluded',
    'exclude needs at least one', 'exclude needs at least one',
    'a number where a keyword', 'bad_faces needs a mesh object name',
    'bad_faces needs a mesh object name', 'bad_faces would replace plc',
    'threshold must not be negative']


def cc09(ck, work, R):
    with open(os.path.join(work, 'cc09_errors.out')) as f:
        got = re.findall(r'^ERROR compute / cv_check: (.*?) *$', f.read(),
                         re.M)
    ck('ERROR lines', len(got), len(got) == len(MESSAGES))
    for g, m in zip(got, MESSAGES):
        ck(m, 'printed', m in g)
    ck('the correct command after them', 'works', len(R) == 1 and
       R[0]['all'] == 241)


CHECKS = {'cc01': cc01, 'cc02': cc02, 'cc03': cc03,
          'cc04': measured('cc04'), 'cc05': measured('cc05'), 'cc06': cc06,
          'cc07': cc07, 'cc08': cc08, 'cc09': cc09,
          'cc10': measured('cc10')}


# ---- the pictures

def picture(path, title, S, polys, pts, val, notes, top):
    """The surface's feature lines, the interface faces (grey), and the
    faces' centers colored by val from 0 to top."""
    P, T, c0, c1 = S[:4]
    if len(S) > 4:
        lines = S[4]
    else:
        lines = C.feature_size(P, T, c0, c1, [math.inf] * len(P))[1]
    s = Svg(560, 440)
    s.text(12, 20, title, size=14, bold=True)
    o = P[0]                      # drawn from here: UTM coordinates
    pr = Projector([C.sub(p, o) for p in P], 30, 44, 500, 300)

    def xy(p):
        return pr(C.sub(p, o))
    for q in polys:
        s.polygon([xy(p) for p in q], fill='#9ab', stroke='#678', width=0.4,
                  opacity=0.16)
    if not lines:                 # a smooth surface: its triangles
        for t in T:
            q = [xy(P[k]) for k in t]
            s.polygon(q, fill='none', stroke='#bbb', width=0.3)
    for a, b in lines:
        (x1, y1), (x2, y2) = xy(P[a]), xy(P[b])
        s.line(x1, y1, x2, y2, color='#222', width=1.1)
    for p, v in sorted(zip(pts, val), key=lambda z: z[1]):
        x, y = xy(p)
        s.circle(x, y, 2.6, fill=ramp(v / top), stroke='#333', width=0.3)
    y = 372
    if pts:
        s.legend(30, y + 4, 180, 9, '0', '%g' % top,
                 'distance / local feature size')
    for k, n in enumerate(notes):
        s.text(240, y + 4 + 16 * k, n, size=12)
    s.save(path)


def layers_picture(path, work, R):
    """cc01: a side view, the cells and the moved sheets."""
    s = Svg(560, 330)
    s.text(12, 20, 'cc01: the surface moved off the interfaces', size=14,
           bold=True)
    for n, (d, r) in enumerate(zip((0.03, 0.07, 0.2), R)):
        x0, y0, u = 20 + 182 * n, 240, 32
        for i in range(6):
            for k in range(6):
                a, b = max(i - .5, 0), min(i + .5, 5)
                e, f = max(k - .5, 0), min(k + .5, 5)
                s.polygon([(x0 + u * a, y0 - u * e), (x0 + u * b, y0 - u * e),
                           (x0 + u * b, y0 - u * f), (x0 + u * a, y0 - u * f)],
                          fill='#cfe3f7' if k in (2, 3) else '#f7e6c4',
                          stroke='#999', width=0.6)
        for z in (1.5 + d, 3.5 + d):
            s.line(x0 - 6, y0 - u * z, x0 + 5 * u + 6, y0 - u * z,
                   color='#c00', width=1.8)
        s.text(x0, y0 + 22, 'moved by %g' % d, size=12, bold=True)
        s.text(x0, y0 + 38, 'over feature size %.3f'
               % r['area']['feature'][4], size=11)
        s.text(x0, y0 + 53, 'over cell size, worst %.3f'
               % r['area']['cell'][4], size=11)
        s.text(x0, y0 + 68, 'beyond 5%%: %d of %d'
               % (r['area']['feature'][0], r['area']['n']), size=11)
    s.save(path)


def draw(key, work, logs, R):
    """The case's picture; its file name in logs."""
    name = key + '.svg'
    path = os.path.join(logs, name)
    if key == 'cc01':
        layers_picture(path, work, R)
        return name

    def surf(f):
        P, T, _, A = C.read_avs(os.path.join(work, f))
        z = [0] * len(T)
        return (P, T, [int(x) for x in A.get('itetclr0', z)],
                [int(x) for x in A.get('itetclr1', z)])
    r = R[0]
    say = ['%d faces, %d of zero area' % (r['all'], r['flat']),
           'beyond 5%%: %d, beyond 10%%: %d, worst %.3f'
           % (r['both']['feature'][0], r['both']['feature'][2],
              r['both']['feature'][4])]
    pts, val, polys, top = [], [], [], 1.0
    if key in ('cc04', 'cc05', 'cc10'):
        v = C.read_vtu(os.path.join(work, key + '_faces.vtu'))
        mats = imt_of(work, key + '.pts')
        X, a = v['Points'], 0
        for i, j, b in zip(v['vertex_i'], v['vertex_j'], v['offsets']):
            q, a = v['connectivity'][a:b], b
            if mats[i] != mats[j]:
                polys.append([tuple(X[3 * k:3 * k + 3]) for k in q])
    files = {'cc02': ('cc02.inp', None, 'the layers in a closed box'),
             'cc03': ('cc03.inp', None, 'a cube of cells inside ghosts'),
             'cc04': ('cc04.inp', 'cc04_bad.inp',
                      'a sphere from mirrored vertices'),
             'cc05': ('cc05.inp', 'cc05_bad.inp',
                      'a fault and a block, every face'),
             'cc06': ('cc06.inp', 'cc06_bad.inp',
                      'the same at UTM coordinates'),
             'cc07': ('cc07_turned.inp', None,
                      'half the triangles turned over'),
             'cc08': ('cc05.inp', 'cc08_bad2.inp',
                      'the faces beyond 10%'),
             'cc09': ('cc02.inp', None,
                      'the surface of the commands that fail'),
             'cc10': ('cc10.inp', 'cc10_bad.inp',
                      'a slanted spike above a flat sheet')}[key]
    if files[1]:
        pts, A = bad_points(work, files[1])
        val = A['rel_feature']
        top = 0.02 if key == 'cc04' else 1.0
    S = surf(files[0])
    if key == 'cc07':
        # the triangles whose normal points to the larger number
        say.append('%d of %d triangles turned (shaded)'
                   % (sum(a > b for a, b in zip(S[2], S[3])), len(S[1])))
        polys = [[S[0][k] for k in t] for t, a, b in zip(*S[1:4]) if a > b]
    if key in ('cc02', 'cc03', 'cc09'):
        # shaded: the surface that the faces are measured against (the
        # triangles between two materials; all of them for the cube)
        polys = [[S[0][k] for k in t] for t, a in zip(S[1], S[2])
                 if a > 0 or key == 'cc03']
    if key == 'cc09':
        say = ['%d commands refused, then one that works' % len(MESSAGES)]
    picture(path, '%s: %s' % (key, files[2]), S, polys, pts, val, say, top)
    return name


def main(work, logs):
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        key, ck = name[:4], Checks()
        with open(os.path.join(work, name + '.lgi')) as f:
            deck = f.read()
        cmd = '\n'.join(dict.fromkeys(
            x for x in deck.split('\n') if 'cv_check' in x))
        out, pic = '', None
        try:
            with open(os.path.join(work, name + '.out'),
                      errors='replace') as f:
                out = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in out and
               'Program received signal' not in out and
               'MMVERIFY' not in out)
            if key != 'cc09':
                ck('ERROR lines', out.count('ERROR'), 'ERROR' not in out)
            R = reports(out)
            CHECKS[key](ck, work, R)
            pic = draw(key, work, logs, R)
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-14s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, pic))
    write_case_page(
        HERE, logs, 'test_cv_check',
        '<code>compute / cv_check / mo_mesh / mo_plc</code> measures how '
        'far the control-volume faces between materials lie from the input '
        'surface, over the cell size and over the surface\'s local feature '
        'size, and compares the volumes. The checker compares its report '
        'and the points of <code>bad_faces</code> with known answers and '
        'with its own brute-force computation (cvlib.py).', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
