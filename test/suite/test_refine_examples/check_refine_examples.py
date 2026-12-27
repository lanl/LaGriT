#!/usr/bin/env python3
"""check_refine_examples.py LAGRIT WORK LOGS

Takes the input files of every example out of the manual page
docs/pages/docs/commands/REFINE_examples.md, runs them with LAGRIT in
WORK/exampleN, and checks the meshes: against geometry computed here,
and against the numbers in the tables of the page. Writes the pictures
in LOGS and summary.html. Python 3, standard library.
"""
import contextlib
import io
import math
import os
import re
import shutil
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.dirname(HERE)
DOCS = os.path.join(SUITE, '..', '..', 'docs', 'pages', 'docs', 'commands')
sys.path[:0] = [os.path.join(DOCS, 'figures'),
                os.path.join(SUITE, 'cv_dual_tools')]
from pagekit import write_case_page                         # noqa: E402
import make_refine_examples_figures as F                    # noqa: E402

R = F.R                         # refinelib of test_refine: reads AVS files


class Case:
    """The checks of one example."""

    def __init__(self, n, title, about, files):
        self.n, self.title, self.about = n, title, about
        self.files = files
        self.checks, self.picture = [], None

    def check(self, what, value, ok):
        self.checks.append((what, value, 'PASS' if ok else 'FAIL'))

    def near(self, what, value, page, tol):
        """value is within tol (a fraction) of the number on the page."""
        self.check(what, '%g (page: %g)' % (value, page),
                   abs(value - page) <= tol * page)


# ---------------------------------------------------------------- the page

def page_parts():
    """{example number: its part of the page}"""
    s = open(F.PAGE, encoding='utf-8').read()
    return {int(p.split('"')[0]): p
            for p in re.split(r'<a name="example-', s)[1:]}


def table(part):
    """{row name: numbers} of the tables with results in part."""
    out = {}
    for line in part.split('\n'):
        w = [c.strip() for c in line.strip().strip('|').split('|')]
        if line.startswith('|') and len(w) > 2:
            try:
                out[w[0]] = [None if c == '-' else float(c) for c in w[1:]]
            except ValueError:
                pass
    return out


# ---------------------------------------------------------------- the meshes

def area(p):
    """Area of a polygon."""
    return abs(sum(p[k - 1][0] * p[k][1] - p[k - 1][1] * p[k][0]
                   for k in range(len(p)))) / 2


def areas(mesh):
    """{material: area} of a triangle mesh."""
    out = {}
    for t, c in zip(mesh[1], mesh[2]):
        out[int(c)] = out.get(int(c), 0) + area([mesh[0][i] for i in t])
    return out


def polygon(text):
    """The corners in a UNG file with one polygon."""
    return [tuple(float(v) for v in ln.split()[-2:])
            for ln in text.split('\n') if len(ln.split()) > 1]


def close(a, b, tol=1e-6):
    return abs(a - b) <= tol * abs(b)


def delaunay_2d(c, name, mesh):
    """The angles that face an edge add up to 180 degrees or less. Four
    vertices almost on one circle may be over by a little: recon leaves
    them, and it does no harm."""
    q = F.measure(mesh)
    P, T = mesh[:2]
    edge = {}
    for t in T:
        for a, k in zip(F.angles([P[i] for i in t]), range(3)):
            edge.setdefault(frozenset(t[:k] + t[k + 1:]), []).append(a)
    over = max(sum(a) for a in edge.values()) - 180
    c.check(name + ': angles that face an edge, over 180 degrees by',
            '%.1e' % max(over, 0), over < .01)
    c.check(name + ': Voronoi centers outside',
            q['obtuse at the boundary'], q['obtuse at the boundary'] == 0)
    return q


def cv_dual(c, d):
    """What cv_dual printed. One or two edges that are Delaunay only to
    .01 degrees may be counted; the mesh itself is checked here."""
    s = open(d + '/screen.txt').read()
    v = re.findall(r'negative A\(ij\) +(\d+)', s)
    c.check('negative coefficients (cv_dual)', v[-1] if v else 'not printed',
            bool(v) and int(v[-1]) < 3)


def tets(mesh):
    """Checks a tet mesh: {material: volume}, the faces on more than two
    tets, and the worst Delaunay face: how far the vertex across it is
    inside the sphere of a tet, over the sphere's radius."""
    P, T, C = mesh
    vol, face = {}, {}
    for t, m in zip(T, C):
        a = P[t[0]]
        u, v, w = ([P[i][k] - a[k] for k in range(3)] for i in t[1:])
        vw, wu, uv = F.cross(v, w), F.cross(w, u), F.cross(u, v)
        d = F.dot(u, vw)
        vol[int(m)] = vol.get(int(m), 0) + abs(d) / 6
        u2, v2, w2 = F.dot(u, u), F.dot(v, v), F.dot(w, w)
        o = [(u2 * vw[k] + v2 * wu[k] + w2 * uv[k]) / (2 * d)
             for k in range(3)] if d else [0, 0, 0]
        r = math.sqrt(F.dot(o, o))
        o = [o[k] + a[k] for k in range(3)]
        for k in range(4):
            face.setdefault(frozenset(t[:k] + t[k + 1:]), []).append(
                (o, r, t[k]))
    many = sum(len(f) > 2 for f in face.values())
    worst = 0
    for f in face.values():
        if len(f) == 2:
            (o, r, i), (p, s, j) = f
            # the smaller sphere: a flat tet has a huge one
            if s < r:
                o, r, j = p, s, i
            if r:
                worst = max(worst, 1 - math.dist(P[j], o) / r)
    return vol, many, worst


def boxes(mesh):
    """The cells of a quadtree or octree as (low corner, width in x)."""
    P, T = mesh[:2]
    out = []
    for t in T:
        lo = [min(P[i][k] for i in t) for k in range(3)]
        out.append((lo, max(P[i][0] for i in t) - lo[0]))
    return out


def grid(cells, unit, dim):
    """{place on the finest grid: width of the cell there}, and how many
    places are in two cells. dim 2: x and y; 3: x, y and z."""
    out, twice = {}, 0
    for lo, w in cells:
        n = round(w / unit)
        k0 = [round(lo[k] / unit) for k in range(dim)]
        places = [()]
        for k in range(dim):
            places = [p + (k0[k] + i,) for p in places for i in range(n)]
        for p in places:
            twice += p in out
            out[p] = w
    return out, twice


def graded(g):
    """The largest ratio of the widths of two neighbors."""
    worst = 1
    for p, w in g.items():
        for k in range(len(p)):
            v = g.get(p[:k] + (p[k] + 1,) + p[k + 1:])
            if v:
                worst = max(worst, v / w, w / v)
    return worst


def widest(g, unit, points):
    """The widest cell that holds one of the points."""
    w = 0
    for p in points:
        # a point on a side of a cell may be in either one: the smaller
        near = [g.get(tuple(math.floor(v / unit + e) for v in p))
                for e in (-1e-6, 1e-6)]
        near = [v for v in near if v]
        w = max(w, min(near) if near else 0)
    return w


def along(line, n=20):
    """Points on a line."""
    return [tuple(a[k] + (b[k] - a[k]) * i / n for k in range(len(a)))
            for a, b in zip(line, line[1:]) for i in range(n)]


# ---------------------------------------------------------------- the checks

def example1(c, d, page):
    m = {n: R.read_avs('%s/bay_%s.inp' % (d, n))[:3]
         for n in ('start', 'a', 'b', 'c')}
    whole = area(polygon(c.files['sf_bay.ung']))
    for k, n in enumerate(('start', 'a', 'b', 'c')):
        c.near(n + ': vertices', len(m[n][0]), page['vertices'][k],
               .05 if k else 0)
        s = sum(areas(m[n]).values())
        c.check(n + ': area, km2', '%.4f (outline: %.4f)' % (s, whole),
                close(s, whole))
    for n in 'abc':
        q = delaunay_2d(c, n, m[n])
        c.check(n + ': longest edge, km', '%.3f' % q['longest edge'],
                q['longest edge'] < 1.1)
    c.check('c: smallest angle, degrees', '%.1f' % q['smallest angle'],
            q['smallest angle'] > 15)
    cv_dual(c, d)


def example2(c, d, page):
    m = {n: R.read_avs('%s/plume_%s.inp' % (d, n))[:3]
         for n in ('start', 'a', 'b', 'c')}
    whole = area(polygon(c.files['cape.ung']))
    for k, n in enumerate(('start', 'a', 'b', 'c')):
        c.near(n + ': vertices', len(m[n][0]), page['vertices'][k], .1)
        s = sum(areas(m[n]).values())
        c.check(n + ': area, km2', '%.4f (outline: %.4f)' % (s, whole),
                close(s, whole))
    for n in 'abc':
        delaunay_2d(c, n, m[n])
    e = {n: F.plume_error(q) for n, q in m.items()}
    for n, ok in (('a', e['a'] < 6), ('b', e['b'] > 20), ('c', e['c'] < 6)):
        c.check(n + ': largest error of the concentration', '%.1f' % e[n], ok)
    cv_dual(c, d)


def example3(c, d, page):
    m = {n: R.read_avs('%s/section_%s.inp' % (d, n))[:3] for n in 'ab'}
    exact = [area(polygon(c.files[f + '.ung']))
             for f in ('alluvium', 'upper', 'lower')]
    wells = F.read_lines(c.files['wells.ung'])
    thin = {}
    for k, n in enumerate('ab'):
        P, T, C = m[n]
        c.near(n + ': vertices', len(P), page['vertices'][k], .1)
        a = areas(m[n])
        c.check(n + ': area of each layer, m2',
                ' '.join('%.1f' % a.get(i, 0) for i in (1, 2, 3)),
                all(close(a.get(i + 1, 0), v) for i, v in enumerate(exact)))
        thin[n] = delaunay_2d(c, n, m[n])['under 20 degrees']
        # the edges within 25 m of a well, by the distance to its line
        near = set()
        for i, p in enumerate(P):
            if p is not None and min(math.dist(p[:2], (
                    q[0][0], min(max(p[1], q[1][1]), q[0][1])))
                    for q in wells) < 25:
                near.add(i)
        long = max(math.dist(P[t[j - 1]], P[t[j]]) for t in T
                   for j in range(3) if t[j] in near and t[j - 1] in near)
        c.check(n + ': longest edge at the wells, m', '%.1f' % long,
                long < 20)
    c.check('triangles under 20 degrees, a and b', '%d, %d' % (
        thin['a'], thin['b']), thin['b'] < .6 * thin['a'])
    cv_dual(c, d)


def example4(c, d, page):
    m = {n: R.read_avs('%s/quad_%s.inp' % (d, n))[:3]
         for n in ('start', 'trib', 'final')}
    trib = F.read_lines(c.files['trib.ung'])
    rio = F.read_lines(c.files['rio.ung'])
    for k, n in enumerate(('start', 'trib', 'final')):
        c.near(n + ': vertices', len(m[n][0]), page['vertices'][k], 0)
        c.near(n + ': cells', len(m[n][1]), page['cells'][k], 0)
        g, twice = grid(boxes(m[n]), 2.5, 2)
        c.check(n + ': covers the box once', '%d places, %d twice' % (
            len(g), twice), len(g) == 240 * 256 and not twice)
        c.check(n + ': largest step between neighbors', '%g times' % graded(g),
                graded(g) <= 2)
    for name, lines, w in (('Pecos and Rio Chama', trib, 5),
                           ('Rio Grande', rio, 2.5)):
        v = max(widest(g, 2.5, along(q)) for q in lines)
        c.check('widest cell on the %s, km' % name, '%g' % v, v <= w)
    t = R.read_avs(d + '/tri.inp')[:3]
    c.check('triangles: vertices of the quadtree', len(t[0]),
            len(t[0]) == len(m['final'][0]))
    q = delaunay_2d(c, 'triangles', t)
    c.check('triangles: smallest angle, degrees',
            '%.2f' % q['smallest angle'], q['smallest angle'] > 26.5)
    cv_dual(c, d)


def example5(c, d, page):
    trace = F.read_lines(c.files['trace.ung'])[0]
    # points on the fault inside the block, away from its cut ends
    pts = [(F.fault_x(y / 10 + .03, z / 10 + .03, trace), y / 10 + .03,
            z / 10 + .03) for y in range(160) for z in range(-60, 20)]
    for k, (n, title) in enumerate((('octree_a', 'a'), ('octree_b', 'b'))):
        m = R.read_avs('%s/%s.inp' % (d, n))[:3]
        c.near(title + ': vertices', len(m[0]), page['vertices'][k + 1], 0)
        c.near(title + ': cells', len(m[1]), page['cells'][k + 1], 0)
        cells = boxes(m)
        if n == 'octree_a':
            g, twice = grid(cells, .25, 3)
            c.check('a: covers the block once', '%d places, %d twice' % (
                len(g), twice), len(g) == 64 * 64 * 32 and not twice)
            c.check('a: largest step between neighbors',
                    '%g times' % graded(g), graded(g) <= 2)
        else:
            # 1 km high: cut each into 1 / w pieces to use the same grid
            g, twice = grid([((q[0], q[1], q[2] + j * w), w)
                             for q, w in cells for j in range(round(1 / w))],
                            .25, 3)
            c.check('b: covers the block once', '%d places, %d twice' % (
                len(g), twice), len(g) == 64 * 64 * 32 and not twice)
        v = widest(g, .25, pts)
        c.check(title + ': widest cell on the fault, km', '%g' % v, v == .25)
    t = R.read_avs(d + '/tet.inp')[:3]
    vol, many, worst = tets(t)
    c.near('tets: vertices', len(t[0]), page['vertices'][3], 0)
    c.check('tets: volume, km3', '%.6f' % sum(vol.values()),
            close(sum(vol.values()), 2048))
    c.check('tets: faces on more than two', many, many == 0)
    c.check('tets: vertex inside a sphere by, of its radius',
            '%.1e' % worst, worst < 1e-4)
    cv_dual(c, d)


def example6(c, d, page):
    m = {n: R.read_avs('%s/ore_%s.inp' % (d, n))[:3]
         for n in ('start', 'refined', 'final')}
    for k, n in enumerate(m):
        c.near(n + ': vertices', len(m[n][0]), page['vertices'][k],
               .1 if k else 0)
        vol, many, worst = tets(m[n])
        c.check(n + ': volume, km3', '%.6f' % sum(vol.values()),
                close(sum(vol.values()), 108))
        c.check(n + ': faces on more than two tets', many, many == 0)
        c.check(n + ': vertex inside a sphere by, of its radius',
                '%.1e' % worst, worst < 1e-4)
    # two half ellipsoids, volumes 2/3 pi a a c
    core = 2 / 3 * math.pi * .9 * .9 * 1.7
    ore = 2 / 3 * math.pi * 1.4 * 1.4 * 2.4 - core
    for i, name, v in ((2, 'ore', ore), (3, 'core', core)):
        c.check('final: volume of the %s, km3' % name, '%.4f (exact: %.4f)' % (
            vol.get(i, 0), v), close(vol.get(i, 0), v, .01))
    cv_dual(c, d)


CASES = {
    1: ('San Francisco Bay', 'compare', '''From an outline to a triangle mesh:
refine only, smooth at the end, or a bit at a time. The area must stay that of
the outline, the edges reach 1 km, and the three meshes end Delaunay with every
Voronoi center inside.'''),
    2: ('Cape Cod', 'compare', '''Refine on a field with constant, junction and
delta. The field is computed here again and compared with its values at the
vertices, interpolated: a and c must follow the plume, b only its edge.'''),
    3: ('Albuquerque Basin', 'compare', '''rivara near two wells (by the
distance to a line) and in a thin layer, exclusive and inclusive. Each layer
keeps its area; inclusive leaves fewer thin triangles.'''),
    4: ('Rio Grande', 'steps', '''A quadtree along rivers. Every cell a river
passes through must be small enough, the cells cover the box once, and no cell
is more than twice as wide as its neighbor. Then its vertices, connected.'''),
    5: ('Pajarito fault', 'section', '''An octree at a surface, split in all
directions (a) and in x and y only (b); then the vertices of a as Delaunay
tets.'''),
    6: ('Bingham Canyon', 'section', '''Refine tets with one material, then
connect with three. The volumes of the ore and the core are compared with those
of the ellipsoids.'''),
}


def main():
    exe, work, logs = (os.path.abspath(a) for a in sys.argv[1:4])
    F.HERE = logs                       # the pictures go there
    decks, parts = F.decks(), page_parts()
    rows, bad = [], 0
    for n in sorted(decks):
        title, picture, about = CASES[n]
        c = Case(n, title, ' '.join(about.split()), decks[n])
        try:
            d = F.run(exe, work, n, decks[n])
            c.check('LaGriT', 'no ERROR', True)
            shutil.copy(d + '/screen.txt', '%s/example%d.stdout' % (logs, n))
            globals()['example%d' % n](c, d, table(parts[n]))
            with contextlib.redirect_stdout(io.StringIO()):
                getattr(F, 'example%d' % n)(d, exe, decks[n])
            c.picture = 'refine_example_%d_%s.svg' % (n, picture)
        except (SystemExit, Exception) as e:
            c.check('run and checks', '%s: %s' % (type(e).__name__, e), False)
        fail = [k for k in c.checks if k[2] == 'FAIL']
        bad += bool(fail)
        print('%-4s example %d, %s: %d checks' % (
            'FAIL' if fail else 'PASS', n, title, len(c.checks)))
        for k in fail:
            print('       %s: %s' % k[:2])
        rows.append(('%d. %s' % (n, title), c.about,
                     'files: ' + '\n       '.join(sorted(decks[n])),
                     c.checks, c.picture))
    # the page itself: its examples are the ones tested, its figures exist
    page = open(F.PAGE, encoding='utf-8').read()
    figures = re.findall(r'src="(figures/[^"]+)"', page)
    lost = [f for f in figures if not os.path.exists(os.path.join(DOCS, f))]
    checks = [('examples on the page', str(sorted(decks)),
               'PASS' if sorted(decks) == sorted(CASES) else 'FAIL'),
              ('figures on the page', '%d, missing: %s' % (
                  len(figures), ' '.join(lost) or 'none'),
               'FAIL' if lost else 'PASS')]
    page_bad = any(k[2] == 'FAIL' for k in checks)
    bad += page_bad
    print('%-4s the page: %d figures' % ('FAIL' if page_bad else 'PASS',
                                         len(figures)))
    rows.append(('the page', 'The page has the examples tested here, and '
                 'every figure it shows is there.', '', checks, None))
    write_case_page(
        HERE, logs, 'test_refine_examples',
        'runs the input files on the manual page REFINE Examples '
        '(docs/pages/docs/commands/REFINE_examples.md) as they are printed '
        'there, and checks the meshes. The pictures are drawn from this run.',
        rows)
    print('%d of %d failed. Pictures: summary.html' % (bad, len(rows)))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
