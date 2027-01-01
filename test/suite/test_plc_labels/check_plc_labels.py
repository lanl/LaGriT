"""check_plc_labels.py WORK LOGS: checks test_plc_labels' runs.

Python 3 standard library only. make_plc_labels.py knows which region is
on each side of every triangle (NAME_want.inp). LaGriT's numbers may be
others, but there must be one of its numbers for each region, 0 for
outside, and they must go up with the height of the centers. The volumes
and centers are computed here from the surface and compared with what
LaGriT printed. Writes summary.html (../cv_dual_tools), with pictures:
a surface from outside, and a cut with the regions and the numbers that
LaGriT gave them.
"""

import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', 'test_cv_check'))
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import cvlib as C  # noqa: E402
from pagekit import read_cases, write_case_page  # noqa: E402
from surfdraw import region_cut, surface_view  # noqa: E402
from svgdraw import Svg  # noqa: E402

LINE = re.compile(r'^ +(\d+)' + r' +(-?\d\.\d+E[-+]\d+)' * 4 + r'$', re.M)


class Checks:
    def __init__(self):
        self.rows = []

    def __call__(self, what, value, ok):
        self.rows.append((what, str(value), 'PASS' if ok else 'FAIL'))


def surface(work, name):
    P, T, _, A = C.read_avs(os.path.join(work, name + '.inp'))
    return P, T, [[int(x) for x in A[k]] if k in A else None
                  for k in ('itetclr0', 'itetclr1')], A


def reports(text):
    """{region: (volume, x, y, z)} of every plc_labels in a LaGriT output,
    and its line with the pieces and regions."""
    out = []
    for blk in text.split('\nplc_labels: the surface ')[1:]:
        blk = blk.split('COMPUTE plc_labels: Done.')[0]
        if 'ERROR' in blk:
            continue
        m = re.search(r'pieces of surface: (\d+), regions: (\d+)', blk)
        out.append((int(m[1]), int(m[2]), {
            int(x[0]): tuple(float(v) for v in x[1:])
            for x in LINE.findall(blk)}, blk))
    return out


def measure(P, T, a, b):
    """{region: (volume, x, y, z)} from the triangles around it. Counted
    from the middle of the points, for coordinates of any size."""
    o = [sum(p[i] for p in P) / len(P) for i in range(3)]
    Q = [C.sub(p, o) for p in P]
    r = {}
    for t, c0, c1 in zip(T, a, b):
        u, v, w = (Q[k] for k in t)
        d = C.dot(u, C.cross(v, w)) / 6
        for m, s in ((c1, d), (c0, -d)):
            z = r.setdefault(m, [0.0] * 4)
            z[0] += s
            for i in range(3):
                z[1 + i] += s * (u[i] + v[i] + w[i]) / 4
    return {m: (z[0],) + tuple(z[1 + i] / z[0] + o[i] for i in range(3))
            for m, z in r.items() if m}


def compare(ck, work, name, rep, pieces=None):
    """The labels of NAME_out.inp against NAME_want.inp, and the report."""
    P, T, (a, b), _ = surface(work, name + '_out')
    P2, T2, (c, d), _ = surface(work, name + '_want')
    ck(name + ': the triangles are as they were', len(T), T == T2)
    pair = set(zip(a + b, c + d))
    n = len({q for _, q in pair})
    ck(name + ': one number for each region, 0 outside',
       '%d regions' % (n - 1),
       len(pair) == n == len({p for p, _ in pair}) and (0, 0) in pair)
    r = measure(P, T, a, b)
    ck(name + ': numbers 1, 2, 3, ...', len(r),
       sorted(r) == list(range(1, len(r) + 1)))
    big = max(max(p[i] for p in P) - min(p[i] for p in P) for i in range(3))

    def key(m):
        # height, then x, then y; equal to 1e-5 of the model is equal
        v = r[m]
        return [round(v[i] / big * 1e5) for i in (3, 1, 2)]
    ck(name + ': from the lowest center up', '',
       all(key(m) < key(m + 1) for m in range(1, len(r))))
    # printed with 7 and 6 digits
    far = 1e-5 * max(abs(x) for p in P for x in p)
    ok = set(rep[2]) == set(r) and rep[1] == len(r)
    for m in r:
        if ok:
            ok = (abs(rep[2][m][0] / r[m][0] - 1) < 1e-6 and
                  max(abs(x - y) for x, y in zip(rep[2][m][1:],
                                                 r[m][1:])) < far)
    ck(name + ': volumes and centers printed', '', ok)
    if pieces:
        ck(name + ': separate pieces', rep[0], rep[0] == pieces)
    return r


def c_pl01(ck, work, out):
    r = compare(ck, work, 'pl01', reports(out)[0], 2)
    ck('volumes by hand', '13.5, 21.5, 1', all(
        abs(r[m][0] - v) < 1e-12 for m, v in ((1, 13.5), (2, 21.5),
                                              (3, 1.0))))


def c_pl02(ck, work, out):
    R = reports(out)
    for s in range(6):
        compare(ck, work, 'pl02_%d' % s, R[s])


def c_pl03(ck, work, out):
    R = reports(out)
    compare(ck, work, 'pl03_balls', R[0], 5)
    compare(ck, work, 'pl03_llab', R[1], 5)
    compare(ck, work, 'pl03_links', R[2], 3)
    compare(ck, work, 'pl03_vertex', R[3], 2)


def c_pl04(ck, work, out):
    compare(ck, work, 'pl04', reports(out)[0], 2)
    ck('the same labels as pl01', '',
       surface(work, 'pl04_out')[2] == surface(work, 'pl04_want')[2])


def c_pl05(ck, work, out):
    compare(ck, work, 'pl05', reports(out)[0], 1)
    ck('the numbers by hand', '', surface(work, 'pl05_out')[2] ==
       surface(work, 'pl05_want')[2])


def c_pl06(ck, work, out):
    _, T, lab, A = surface(work, 'pl06_out')
    _, T2, right, _ = surface(work, 'pl06_wrong')
    ck('the labels that were there are replaced', '',
       'itetclr0 and itetclr1 of plc replaced' in out and
       not {5, 6} & set(lab[0] + lab[1]) and T == T2)
    ck('the attribute keep is as it was', '', set(A['keep']) == {9.0})
    # labels replaced, then labels made
    for blk in out.split('COMPUTE plc_labels: Done.')[1:]:
        ck('other is still current', '', re.search(
            r'current.*\(CMO\) is: other', blk) is not None)
    _, _, lab, _ = surface(work, 'pl06_open_out')
    ck('after an ERROR nothing has changed', '',
       set(lab[0]) == {7} and set(lab[1]) == {8})


# the surfaces in the picture of each case, and where each is cut: this
# part of the way from the front to the back
SHOW = {'pl01': [('pl01', 0.47)], 'pl02': [('pl02_0', 0.47), ('pl02_3', 0.47)],
        'pl03': [('pl03_balls', 0.497), ('pl03_llab', 0.497),
                 ('pl03_links', 0.497), ('pl03_vertex', 0.497)],
        'pl04': [('pl04', 0.47)], 'pl05': [('pl05', 0.47)],
        'pl06': [('pl06', 0.47)], 'pl07': [('pl07', 0.47)],
        'pl08': [('pl08', 0.47)]}


def picture(path, work, shown):
    """A row for each surface: from outside, and the cut"""
    s = Svg(660, 300 * len(shown))
    for k, (name, part) in enumerate(shown):
        P, T, (a, b), _ = surface(work, name + '_out')
        S = P, T, a, b
        y = [p[1] for p in P]
        s.text(12, 300 * k + 20, '%s: %d triangles' % (name, len(T)),
               size=14, bold=True)
        surface_view(s, S, (12, 300 * k + 40, 300, 245))
        s.text(345, 300 * k + 20, 'a cut: %d regions in all' % len(
            set(a + b) - {0}), size=14, bold=True)
        region_cut(s, S, min(y) + part * (max(y) - min(y)),
                   (345, 300 * k + 40, 300, 245))
    s.save(path)


WRONG = (('compute/plc_labels', 'one mesh object is needed, and'),
         ('compute/plc_labels/7', 'mo_plc must be a mesh object name'),
         ('compute/plc_labels/nosuch', 'no mesh object nosuch'),
         ('compute/plc_labels/empty', 'empty has no triangles'),
         ('compute/plc_labels/hex', 'hex must be triangles only'),
         ('compute/plc_labels/quad', 'quad must be triangles only'),
         ('compute/plc_labels/plc/more', 'one mesh object is needed, and'),
         ('compute/plc_labels/m_open', 'not closed, open edges: 3'),
         ('compute/plc_labels/m_twice', 'edges with two triangles on top '
          'of each other: 3'),
         ('compute/plc_labels/m_flat', 'triangles of zero area: 1'),
         ('compute/plc_labels/m_seam', 'vertices at the same place as '
          'another: 16'),
         ('compute/plc_labels/m_kind', 'itetclr0 of m_kind is not whole '
          'numbers per cell'))


def c_pl07(ck, work, out):
    got = [ln[len('ERROR compute / plc_labels: '):] for ln in
           out.split('\n') if ln.startswith('ERROR compute / plc_labels')]
    ck('ERRORs', len(got), len(got) == len(WRONG) == out.count('\nERROR') and
       '  errors     12 commands' in out)
    for (cmd, text), g in zip(WRONG, got):
        ck(cmd, g, g.startswith(text) and
           'error in command : ' + cmd + '\n' in out)
    # the three places of m_open: the sides of the triangle left out
    P, T, _, _ = surface(work, 'pl07_twice')
    at = [tuple(float(x) for x in ln.split()[1:]) for ln in out.split(
        'open edges: 3\n')[1].split('\n')[:3]]
    t = T[0]
    want = {tuple((x + y) / 2 for x, y in zip(P[t[i]], P[t[(i + 1) % 3]]))
            for i in range(3)}
    ck('the places of the open edges', len(at), set(at) == want)
    # what the ERRORs say to try
    _, T, _, A = surface(work, 'pl07_rim')
    ck('plc_check / lines: the open edges have nfacets 1', '',
       A['nfacets'].count(1.0) == 3)
    R = reports(out)
    ck('m_seam after filter and rmpoint', '%d region, volume %g' % (
        R[0][1], R[0][2][1][0]), R[0][1] == 1 and R[0][2][1][0] == 8.0)
    compare(ck, work, 'pl07', R[1], 2)


def c_pl08(ck, work, out):
    compare(ck, work, 'pl08', reports(out)[0], 2)
    before = out.split('\nplc_labels: the surface')[0]
    ck('plc_check without labels: open edges', 0,
       '  closed: 0 open edges' in before and 'open edges: 0' in before)
    ck('plc_check without labels says what sets them', '',
       '\n  Try: compute / plc_labels / plc sets them\n' in before)
    ck('RESULT: GOOD', out.count('RESULT: GOOD'),
       out.count('RESULT: GOOD') == 3)
    v = [float(x) for x in re.findall(
        r'^ +[123] +(\S+) +\S+ +\S+ %$', out, re.M)]
    ck('volumes of the cells', v, len(v) == 3 and all(
        abs(x / y - 1) < 1e-3 for x, y in zip(v, (13.5, 21.5, 1.0))))
    a = surface(work, 'pl08_out')[2]
    b = surface(work, 'pl08_seven')[2]
    ck('region 2 is 7 now', '', all(
        [7 if x == 2 else x for x in a[k]] == b[k] for k in (0, 1)))


def main(work, logs):
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        ck, pic = Checks(), None
        with open(os.path.join(work, name + '.lgi')) as f:
            deck = f.read()
        cmd = '\n'.join(dict.fromkeys(
            x for x in deck.split('\n') if 'plc_labels' in x))
        try:
            with open(os.path.join(work, name + '.out'),
                      errors='replace') as f:
                out = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in out and
               'Program received signal' not in out and
               'MMVERIFY' not in out)
            if name[:4] not in ('pl06', 'pl07'):
                ck('ERROR lines', out.count('ERROR'), 'ERROR' not in out)
            globals()['c_' + name[:4]](ck, work, out)
            pic = name + '.svg'
            picture(os.path.join(logs, pic), work, SHOW[name[:4]])
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-18s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, pic))
    write_case_page(
        HERE, logs, 'test_plc_labels',
        '<code>compute / plc_labels / mo_plc</code> finds the regions that '
        'a triangle surface encloses and writes their numbers on both '
        'sides of every triangle. The surfaces come without labels, with '
        'half of their triangles turned over; the right regions are known '
        'from how they were made (flood fill of blocks, nested spheres, '
        'linked rings). The pictures: a surface from outside, and a cut with '
        'the regions in colors and the numbers that LaGriT gave them.', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
