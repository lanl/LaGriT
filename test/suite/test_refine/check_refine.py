"""check_refine.py WORK LOGS: checks the runs of test_refine, draws a
picture of every case (LOGS/NAME.svg), and writes summary.html.

Every answer is worked out here (refinelib.py, from the manual) and
compared with the mesh that LaGriT wrote. Python 3 standard library only.
Exit status 1 if a check fails.
"""
import os
import sys
HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, '..', 'cv_dual_tools'))
import refinelib as R  # noqa: E402
from refine_cases import CASES, TREE, TYPES  # noqa: E402
from pagekit import esc, write_case_page  # noqa: E402
from svgdraw import Svg  # noqa: E402

FILL = ('#cfe2f5', '#fbdfb8', '#d5ecc9')      # material 1, 2, 3
OLD, NEW, BAD, SET = '#7d8b99', '#1155cc', '#cc2222', '#cc2222'


class Run:
    """A finished run of case c: log (the screen output) and out, the mesh
    it wrote: (P, T, C, vertex attributes, cell attributes), or None."""

    def __init__(self, c, work):
        self.c = c
        d = os.path.join(work, c.name)
        self.log = open(d + '/log', encoding='latin-1').read()
        p = d + '/out.inp'
        self.out, self.unread = None, False
        if os.path.exists(p):
            try:
                self.out = R.read_avs(p)
                if any(v < 0 or v >= len(self.out[0])
                       for t in self.out[1] for v in t):
                    self.out, self.unread = None, True
            except (ValueError, IndexError):
                self.unread = True          # '**' for a number, ...
        # places are compared in units of the size of the mesh, from its
        # first vertex, so that UTM coordinates lose nothing
        P = c.M[0]
        self.o = P[0]
        self.big = max(abs(a - b) for q in P for a, b in zip(q, P[0]))
        self.old = {self.key(q) for q in P}

    def key(self, p):
        return tuple(round((a - b) / self.big, 6) + 0.0
                     for a, b in zip(p, self.o))

    def new(self):
        """{key: vertex number} of the vertices that are new and used by a
        cell."""
        used = {v for t in self.out[1] for v in t}
        n = {}
        for i, p in enumerate(self.out[0]):
            if i in used and self.key(p) not in self.old:
                n.setdefault(self.key(p), i)
        return n

    def new_places(self):
        return [self.out[0][i] for i in self.new().values()]

    def compare(self, want):
        """How many new places there are, how many of want are missing, and
        how many are not in want."""
        n, w = set(self.new()), {self.key(p) for p in want.values()}
        return len(n), len(w - n), len(n - w)

    def at_new(self, want, name):
        """(old vertices, value of attribute name) for the vertices of want
        that were made."""
        n = self.new()
        return [(o, self.out[3][name][n[self.key(p)]])
                for o, p in want.items() if self.key(p) in n]


def why_stopped(log):
    """What kept LaGriT from finishing, or ''."""
    if 'corrupted' in log or 'PANIC' in log:
        return 'an array overrun (mmverify)'
    if 'successfully completed' not in log:
        return 'LaGriT stopped (a crash)' if 'SIG' in log or \
            'Backtrace' in log else 'LaGriT did not finish'
    return ''


def picture(r, path):
    """Before and after, side by side: the cells in the color of their
    material, the point set (red), the new vertices (blue), those missing
    (red ring) or not asked for (red cross), cells turned over (red)."""
    c = r.c
    flat = c.kind in ('tri', 'quad')
    bent = flat and len({p[2] for p in c.M[0]}) > 1

    def proj(p):
        """An oblique view, in units of the mesh's size."""
        x, y, z = ((a - b) / r.big for a, b in zip(p, r.o))
        if bent:
            return x + .45 * y, .45 * y + z
        return (x, y) if flat else (x + .42 * z, y + .5 * z)
    q = [proj(p) for p in c.M[0]]
    x0, y0 = min(a for a, _ in q), min(b for _, b in q)
    wx, wy = max(a for a, _ in q) - x0, max(b for _, b in q) - y0
    W, H, top = 300, 250, 26
    s = min((W - 30) / wx, (H - 20) / wy)
    svg = Svg(2 * W + 10, H + top + 6)
    svg.text(W / 2, 17, 'before: %d vertices, %d cells' % (
        len(c.M[0]), len(c.M[1])), 13, 'middle')
    svg.text(W * 1.5 + 10, 17, 'after: %d vertices, %d cells' % (
        len(r.out[0]), len(r.out[1])) if r.out else 'after: no mesh', 13,
        'middle')
    for k, m in enumerate((c.M, r.out)):
        def at(p, k=k):
            a, b = proj(p)
            return (k * (W + 10) + (W - s * wx) / 2 + s * (a - x0),
                    top + H - (H - s * wy) / 2 - s * (b - y0))
        if not m:
            svg.text(W * 1.5 + 10, top + H / 2, why_stopped(r.log) or
                     'no mesh written', 15, 'middle', BAD, True)
            continue
        P, T, C = m[:3]
        if flat:
            sg = 1 if bent or sum(R.size(c.kind, [c.M[0][i] for i in t])
                                  for t in c.M[1]) > 0 else -1
            for t, mat in zip(T, C):
                over = not bent and sg * R.size(
                    c.kind, [P[i] for i in t]) <= 0
                svg.polygon([at(P[i]) for i in t], '#ee5555' if over else
                            FILL[(mat - 1) % 3], '#567', 1.0, .85)
        else:
            # the edges of the cells; in the back thinner and lighter
            e = {}
            for t, mat in zip(T, C):
                for a, b in R.EDGES[c.kind]:
                    e[tuple(sorted((t[a], t[b])))] = mat
            many = len(set(C)) > 1
            old = {tuple(sorted((r.key(c.M[0][t[a]]), r.key(c.M[0][t[b]]))))
                   for t in c.M[1] for a, b in R.EDGES[c.kind]}
            for (a, b), mat in sorted(e.items()):
                here = tuple(sorted((r.key(P[a]), r.key(P[b]))))
                col = OLD if k == 0 or here in old else '#8fb3e6'
                if many:
                    col = ('#5b8fc7', '#d9912b', '#5f9e45')[(mat - 1) % 3]
                svg.line(*at(P[a]), *at(P[b]), color=col,
                         width=1.0 if k == 0 or here in old else .7)
        if k == 0:
            for v in c.S or ():
                svg.circle(*at(P[v]), 5, SET)
        else:
            w = {r.key(p): p for p in (c.want or {}).values()}
            n = r.new()
            for key, i in n.items():
                x, y = at(P[i])
                if c.want is not None and key not in w:
                    svg.line(x - 5, y - 5, x + 5, y + 5, BAD, 2)
                    svg.line(x - 5, y + 5, x + 5, y - 5, BAD, 2)
                else:
                    svg.circle(x, y, 2.6 if len(n) > 60 else 3.4, NEW)
            for key, p in w.items():
                if key not in n:
                    svg.circle(*at(p), 5, 'none', BAD, 1.6)
    svg.save(path)


def table(results):
    """The overview: criterion against refine type for each mesh type, the
    result of the case that tests the pair, a link to its row."""
    h = ['<h2>Criterion, refine type and mesh</h2><p>Each cell links to its '
         'case. "-": not in the manual, LaGriT must refuse it (cases '
         'refused_*).</p><table><tr><th></th>']
    kinds = [('tri', TYPES), ('tet', TYPES), ('quad', ('element',)),
             ('hex', ('element',))]
    for k, ts in kinds:
        h += ['<th>%s<br>%s</th>' % (k, t) for t in ts]
    h.append('</tr>')
    for rule in ('constant', 'junction', 'maxsize', 'delta', 'aspect',
                 'lambda'):
        h.append('<tr><th>%s</th>' % rule)
        for k, ts in kinds:
            for t in ts:
                n = '%s_%s_%s' % (rule, k, t)
                h.append('<td><a class="%s" href="#%s">%s</a></td>' % (
                    results[n], n, results[n]) if n in results else
                    '<td>-</td>')
        h.append('</tr>')
    return ''.join(h) + '</table>'


def main():
    work, logs = sys.argv[1:3]
    rows, results = [], {}
    for c in CASES:
        r = Run(c, work)
        stop = why_stopped(r.log)
        checks = []
        if stop:
            checks.append(('LaGriT', stop, 'FAIL'))
        elif not r.out:
            checks.append(('LaGriT', 'wrote a mesh that cannot be read' if
                           r.unread else 'wrote no mesh', 'FAIL'))
        else:
            for f in c.checks:
                what, v, ok = f(r)
                checks.append((what, v, {True: 'PASS', False: 'FAIL',
                                         None: 'MEASURED'}[ok]))
        picture(r, os.path.join(logs, c.name + '.svg'))
        bad = any(k[2] == 'FAIL' for k in checks)
        results[c.name] = 'FAIL' if bad else 'PASS'
        print('%-34s %s' % (c.name, results[c.name]))
        for what, v, ok in checks:
            if ok == 'FAIL':
                print('    %s: %s' % (what, v))
        rows.append((c.name, c.about, (c.pre + c.cmds).strip(), checks,
                     c.name + '.svg'))
    n = sum(v == 'FAIL' for v in results.values())
    what = ('refine, on meshes of a few cells: which cells, faces and edges '
            'each criterion picks, what each refine type does with them, '
            'point sets, materials, and the other methods. The new vertices '
            'must be exactly the ones the manual asks for, as worked out in '
            'Python, and the mesh as sound as before. %d cases.' % len(CASES))
    key = ('<p><b>The pictures:</b> the mesh before and after. Red dots: the '
           'point set. Blue dots: new vertices; light blue lines: new edges '
           '(tets, hexes). Red ring: a new vertex that is missing; red cross: '
           'one that was not asked for; red triangle: turned over. Blue, '
           'orange and green are materials 1, 2 and 3.</p>')
    write_case_page(HERE, logs, 'test_refine', what, rows,
                    key + table(results) + '<h2>The cases</h2>')
    # larger pictures than the other pages (two meshes in each), and a name
    # on every row for the links of the table
    p = os.path.join(HERE, 'summary.html')
    s = open(p).read().replace('" width="300">', '" width="430">')
    s = s.replace('max-width:1250px', 'max-width:1400px')
    s = s.replace('max-width:420px;overflow-x:auto;white-space:pre',
                  'max-width:330px;white-space:pre-wrap;'
                  'overflow-wrap:anywhere')
    for name in results:
        s = s.replace('<tr><td>%s<details>' % esc(name),
                      '<tr id="%s"><td>%s<details>' % (name, esc(name)), 1)
    with open(p, 'w') as f:
        f.write(s)
    print('\n%d cases, %d failed. Pictures: %s' % (len(CASES), n, p))
    return 1 if n else 0


if __name__ == '__main__':
    sys.exit(main())
