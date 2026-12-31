"""check_short_reports.py WORK LOGS: checks test_short_reports' runs.

Python 3 standard library only. Writes summary.html
(../cv_dual_tools/pagekit.py).
"""
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
from pagekit import read_cases, write_case_page  # noqa: E402

# words that only the detail lines have
DETAIL = ('cv_dual summary', 'histogram', 'WHOLE MESH', 'COMPUTATIONAL MESH',
          'log/tty', 'cvx_', 'Material  ', 'faces paired', 'local feature')


# the echo of the next command
NEXT = re.compile(r'\n(?:(?:compute|dump|connect|mode|createpts|cmo|perturb|'
                  r'read|extract|pset|hextotet)/[^:\n]*|finish)(?=\n)')


def blocks(text, start):
    """The parts of the output that begin with the echo of a command."""
    out = text.replace('\n Enter a command', '').split('\n' + start)[1:]
    return [NEXT.split(b)[0] for b in out]


def value(blk, what):
    m = re.search(r'^  ' + re.escape(what) + r' +([-\d.]+)', blk, re.M)
    return float(m[1])


def word(blk, what):
    m = re.search(r'^  ' + re.escape(what) + r'.* (OK|NOTE|LOOK)$', blk, re.M)
    return m[1] if m else 'none'


def details(blk):
    return [w for w in DETAIL if w in blk]


def volumes(blk):
    return {int(a): (float(b), float(c), float(d)) for a, b, c, d in
            re.findall(r'^ +(\d+) +(\S+E\S+) +(\S+E\S+) +(\S+) %$', blk,
                       re.M)}


def files(ck, work, blk, want):
    """The list of files: the names wanted, each with its size."""
    got = re.findall(r'^    (\S+\.\w+) +([\d.]+) ([MK])B', blk, re.M)
    ck('files listed', ' '.join(g[0] for g in got),
       [g[0] for g in got] == want)
    bad = []
    for name, x, u in got:
        n = os.path.getsize(os.path.join(work, name))
        if abs(n / {'M': 1e6, 'K': 1e3}[u] - float(x)) > 0.0501:
            bad.append(name)
    ck('sizes as on the disk', ' '.join(bad) or 'all', not bad)




def fehm(n):
    """dump / fehm's files, the names beginning with n."""
    return [n + x for x in (
        'f.fehmn', 'f.stor', 'f_material.zone', 'f_multi_mat.zone',
        'f_interface.zone', 'f_outside.zone', 'f_outside_vor.area',
        'view.pvd', 'view_mesh.vtu', 'view_cells.vtu')]


def sr01(ck, work, out):
    cv = blocks(out, 'compute/cv_check')[0]
    dumps = blocks(out, 'dump/')
    for what in ('Delaunay violations', 'negative volumes',
                 'negative coefficients', 'worst face off its surface',
                 'largest error of a volume'):
        ck('cv_check: ' + what, '%g %s' % (value(cv, what), word(cv, what)),
           word(cv, what) == 'OK')
    v = volumes(cv)
    ck('volumes 3 and 5', ' '.join('%g' % v[m][0] for m in v),
       len(v) == 2 and abs(v[1][0] - 3) < 1e-4 and abs(v[2][0] - 5) < 1e-4)
    ck('RESULT', cv.count('RESULT: GOOD, all 5 checks passed'),
       'RESULT: GOOD, all 5 checks passed' in cv)
    ck('four reports, all GOOD', out.count('RESULT: GOOD'),
       out.count('RESULT: GOOD') == 4 and out.count('RESULT') == 4)
    ck('no detail lines', details(cv) + sum((details(b) for b in dumps), []),
       not details(cv) and not any(details(b) for b in dumps))
    ck('nothing to try', out.count('Try:'), 'Try:' not in out)
    files(ck, work, dumps[0], fehm('a'))
    files(ck, work, dumps[1], ['as.stor'])
    files(ck, work, dumps[2], ['ac.stor'])
    # the table against the zone file, and the cells of cv_check
    rows = re.findall(r'^ +(\d) +(\d+) +([\d.]+)% +(\d+)$', dumps[0], re.M)
    with open(os.path.join(work, 'af_material.zone')) as f:
        z = [int(n) for n in re.findall(r'nnum\s+(\d+)', f.read())]
    ck('cells of each material, as in the zone file',
       ' '.join(r[1] for r in rows), [int(r[1]) for r in rows] == z)
    ck('cells, all', sum(z), sum(z) == value(cv, 'cells'))
    ck('shares add up', sum(float(r[2]) for r in rows),
       abs(sum(float(r[2]) for r in rows) - 100) < 0.11)
    with open(os.path.join(work, 'af_multi_mat.zone')) as f:
        z = [int(n) for n in re.findall(r'nnum\s+(\d+)', f.read())]
    ck('connections, as in the zone file', ' '.join(r[3] for r in rows),
       [int(r[3]) for r in rows] == z)
    sides = re.findall(r'^    (top|bottom|left_w|right_e|back_n|front_s) +'
                       r'(\d+)$', dumps[0], re.M)
    with open(os.path.join(work, 'af_outside.zone')) as f:
        z = [int(n) for n in re.findall(r'nnum\s+(\d+)', f.read())]
    ck('outside faces, as in the zone file', ' '.join(s[1] for s in sides),
       len(z) == 6 and [int(s[1]) for s in sides] == z)


def sr02(ck, work, out):
    on, off = out.split('mode/verbose/off')
    ck('verbose: the details', ' '.join(details(on)),
       len(details(on)) == len(DETAIL))
    ck('off: none', details(blocks(off, 'compute/cv_check')[0]),
       not details(blocks(off, 'compute/cv_check')[0]))
    # each line of sr01's reports is here too (with other times
    with open(os.path.join(work, 'sr01_good.out')) as f:
        short = f.read()
    a = blocks(short, 'compute/cv_check') + blocks(short, 'dump/')
    # and other file names)
    def same(x):
        x = re.sub(r'Done(\.|, [\d.]+ s)$', 'Done', x)
        return ' '.join(re.sub(r'\b[ab](f|s|c|view)\b|\b[ab](f|view)_', '*',
                               x).split())
    lines = set(same(x) for x in on.split('\n'))
    miss = [x for b in a for x in b.split('\n')[1:] if same(x) not in lines]
    ck('the short reports of sr01, lines missing', len(miss), not miss)


def looked(ck, name, blk, tries):
    """A report with a check that is not OK."""
    ck(name + ': LOOK', len(re.findall(r'LOOK$', blk, re.M)),
       re.search(r'LOOK$', blk, re.M) is not None)
    ck(name + ': checks to look at', 'checks to look at' in blk,
       'checks to look at' in blk and 'RESULT: GOOD, the' not in blk)
    ck(name + ': Try', tries, tries in blk)
    k = blk.find('All the numbers of the checks:')
    ck(name + ': every number below it', k > 0,
       k > 0 and 'cv_dual summary' in blk[k:] and
       'cv_dual summary' not in blk[:k])


def sr03(ck, work, out):
    a = blocks(out, 'compute/cv_check') + blocks(out, 'dump/stor/')
    looked(ck, 'cv_check', a[0], 'Try: createpts / conforming_voronoi')
    looked(ck, 'dump / stor', a[2], 'Try: createpts / conforming_voronoi')
    looked(ck, 'cv_check, 23', a[1], 'They go from 1 to 99')
    looked(ck, 'dump / stor, 23', a[3], 'They go from 1 to 99')


def sr04(ck, work, out):
    a = blocks(out, 'dump/stor/')
    looked(ck, 'dump / stor', a[0], 'or the word hybrid')
    n = [int(x) for x in re.findall(r'negative A\(ij\) +(\d+)', a[0] + a[1])]
    ck('negative A(ij): Voronoi, hybrid', '%d %d' % (n[0], n[-1]),
       n[0] > 0 and n[-1] == 0)
    ck('hybrid: its own lines', 'after stage B' in a[1],
       'after stage B' in a[1])


def sr05(ck, work, out):
    a = blocks(out, 'compute/cv_check')
    looked(ck, 'large cells', a[0], 'cells_across with t_min')
    what = 'worst face off its surface'
    ck('worst face: before, after', '%g %g %%' % (
        value(a[0], what), value(a[1], what)), value(a[1], what) < 5)
    ck('after: GOOD', 'all 5 checks passed' in a[1],
       'RESULT: GOOD, all 5 checks passed' in a[1])


def sr06(ck, work, out):
    a = blocks(out, 'compute/cv_check')
    what = 'worst face off its surface'
    ck('large cells: NOTE', word(a[0], what), word(a[0], what) == 'NOTE' and
       'RESULT: GOOD, the mesh can be used, with 1 note' in a[0])
    ck('Try', 'smaller cells', 'cells cut across small bends' in a[0] and
       'Try: smaller cells there (h_ceiling' in a[0])
    ck('no detail lines', details(a[0]), not details(a[0]))
    ck('worst face: before, after', '%g %g %%' % (
        value(a[0], what), value(a[1], what)), word(a[1], what) == 'OK' and
       'RESULT: GOOD, all 5 checks passed' in a[1])


def sr07(ck, work, out):
    a = blocks(out, 'dump/stor/')
    for n, b in (('dump / stor', a[0]),
                 ('cv_check', blocks(out, 'compute/cv_check')[0])):
        ck(n + ': refused, with the reason', 'zero or negative' in b,
           'tets with zero or negative volume' in b and 'ERROR' in b and
           'faces paired' in b)
        ck(n + ': Try', 'connect', 'Try: connect / exact / noadd' in b)
    ck('connect again: GOOD', 'RESULT: GOOD' in a[1], 'RESULT: GOOD' in a[1])
    n = out.count('ERROR mode/verbose needs on or off')
    ck('errors of mode / verbose', n, n == 2)


def sr08(ck, work, out):
    b = blocks(out, 'dump/fehm')[0]
    ck('area, length, triangle edge', 'yes',
       'V(i):  area of' in b and 'A(ij): length of' in b and
       'triangle edge length' in b and 'the triangles' in b)
    ck('GOOD', 'RESULT: GOOD' in b, 'RESULT: GOOD' in b)
    files(ck, work, b, fehm('h'))


def sr09(ck, work, out):
    b = blocks(out, 'condition/')[0]
    ck('condition: all units, the thin one gone', len(volumes2(b)),
       len(volumes2(b)) == 3 and 'gone   (' in b and
       '% of the model changed its unit.' in b)
    p = blocks(out, 'compute/plc_check')
    ck('plc_check before: NOT fit, with the numbers', 'Try' in p[0],
       'NOT fit to mesh: thin' in p[0] and 'Try: condition' in p[0] and
       'places that are too close' in p[0] and
       word(p[0], 'condition: nothing is thinner') == 'LOOK')
    ck('after: GOOD, no numbers', 'fit to mesh' in p[1],
       'RESULT: GOOD, fit to mesh' in p[1] and
       'open edges:' not in p[1] and 'places that' not in p[1])
    c = blocks(out, 'createpts/conforming')[0]
    rows = re.findall(r'^ +(\d+) +(\d+) +([\d.]+)%$', c, re.M)
    total = int(re.search(r'Total +(\d+)', c)[1])
    ghosts = int(re.search(r'ghosts +(\d+)', c)[1])
    n = int(re.search(r'mo_v: (\d+) vertices', c)[1])
    ck('createpts: the table adds up', '%d + %d = %d' % (total, ghosts, n),
       sum(int(r[1]) for r in rows) == total and total + ghosts == n)
    k = blocks(out, 'connect/')[0]
    m = re.search(r'mo_v: (\d+) tets, all (\d+) vertices connected', k)
    ck('connect: all vertices', m[2], int(m[2]) == n)
    v = blocks(out, 'compute/cv_check')[0]
    ck('cv_check: as many cells', '%g' % value(v, 'cells'),
       value(v, 'cells') == total and 'RESULT: GOOD, all 5' in v)
    ck('no commands of LaGriT itself, no prompt', out.count('\nfinish'),
       out.count('\nfinish') == 1 and 'Enter a command' not in out)
    s = out.split(' SUMMARY')[1]
    ck('SUMMARY', 'plc_check LOOK, plc_check GOOD, cv_check GOOD',
       'plc_check LOOK, plc_check GOOD, cv_check GOOD' in s)


def volumes2(blk):
    """condition's table: the units"""
    return re.findall(r'^ +(\d+) +(\S+E\S+) +(\S+E\S+) +(\S+%|gone)', blk,
                      re.M)


def sr10(ck, work, out):
    k = blocks(out, 'connect/')[0]
    m = re.search(r'(\d+) of (\d+) vertices are NOT connected', k)
    ck('connect: vertices left out', m and m[0], m is not None and
       m.groups() == ('60', '204'))
    ck('connect: a short list', len(k.split('\n')), len(k.split('\n')) < 60)
    b = blocks(out, 'dump/stor/')[0]
    ck('dump / stor: not GOOD', 'vertices in no cell' in b,
       'vertices in no cell' in b and 'checks to look at' in b and
       'RESULT: GOOD, all files' not in b)
    ck('the summary says LOOK', 'dump / stor LOOK' in out,
       'dump / stor LOOK' in out)
    k = blocks(out, 'connect/')[1]
    m = re.search(r'all (\d+) vertices connected', k)
    ck('spike: all vertices connected', m and m[0], m is not None)
    b = blocks(out, 'dump/stor/')[1]
    ck('spike: dump / stor GOOD', '', 'RESULT: GOOD, all files' in b)


class Checks:
    def __init__(self):
        self.rows = []

    def __call__(self, what, val, ok):
        self.rows.append((what, str(val), 'PASS' if ok else 'FAIL'))


def main(work, logs):
    rows, bad = [], 0
    for name, about in read_cases(os.path.join(HERE, 'cases.txt'), 2):
        ck = Checks()
        with open(os.path.join(work, name + '.lgi')) as f:
            cmd = '\n'.join(dict.fromkeys(
                x for x in f.read().split('\n')
                if re.match('compute|dump|mode', x)))
        try:
            with open(os.path.join(work, name + '.out')) as f:
                out = f.read()
            with open(os.path.join(work, name + '.log')) as f:
                log = f.read()
            ck('LaGriT finished', 'yes',
               'LaGriT successfully completed' in out)
            # Carl's rule: the screen and lagrit.out say the same (stack
            # and the prompts apart)
            a = [x for x in out.split('\n')
                 if x != ' Enter a command' and 'set idebug' not in x]
            ck('screen and lagrit.out the same', len(a),
               a == log.split('\n'))
            wide = [x for b in blocks(out, 'compute/cv_check')
                    + blocks(out, 'dump/') for x in b.split('\n')
                    if len(x) > 80]
            ck('lines over 80 characters', len(wide), not wide)
            globals()[name[:4]](ck, work, out)
        except Exception as e:  # a missing or broken output file
            ck('could not check', '%s: %s' % (type(e).__name__, e), False)
        fails = [c for c in ck.rows if c[2] == 'FAIL']
        bad += bool(fails)
        print('  %s  %-14s %d checks%s' % (
            'FAIL' if fails else 'PASS', name, len(ck.rows),
            ''.join('\n        FAIL %s: %s' % c[:2] for c in fails)))
        rows.append((name, about, cmd, ck.rows, None))
    write_case_page(
        HERE, logs, 'test_short_reports',
        'The short reports of <code>compute / cv_check</code>, <code>dump / '
        'fehm</code>, <code>stor</code> and <code>control_volume</code>: '
        'one line for each check when all is good; every number, and what '
        'to try, when it is not. Each suggestion is followed, and the '
        'result must be good. <code>mode / verbose / on</code> shows every '
        'line.', rows)
    print('\npassed %d   failed %d' % (len(rows) - bad, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
