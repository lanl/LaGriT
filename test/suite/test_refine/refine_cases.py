"""refine_cases.py WORK: the cases of test_refine, and their decks.

Writes, for each case, WORK/NAME/in.inp (the mesh) and in.lgi (the
commands; run by run_refine_tests.sh). check_refine.py imports the table
CASES. Python 3 standard library only.

A case holds its mesh, field and point set, the refine commands, and a
list of checks. A check is a function of the finished run (check_refine.Run)
that returns (what was checked, the value found, True / False / None for
measured only).
"""
import math
import os
import random
import sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import refinelib as R  # noqa: E402

CASES = []
TYPES = ('element', 'face', 'edge', 'faceedge', 'tetedge')
TREE = ('quad', 'hex')     # refined cells stay in the mesh object as parents


class Case:
    """name; about: What it does; kind; cmds: the refine commands; checks;
    M: the mesh; F: the field fld; S: the point set p1, or None; pre:
    commands before (shown too); want: {ids: place} or None."""

    def __init__(self, name, about, kind, cmds, checks, M=None, F=None,
                 S=None, pre='', want=None, after=''):
        self.name, self.about, self.kind = name, about, kind
        self.cmds, self.checks = cmds, checks
        self.M = M or one(R.mesh(kind))
        self.F = F or field(self.M[0])
        self.S, self.pre, self.want, self.after = S, pre, want, after
        CASES.append(self)

    def deck(self):
        """The LaGriT commands of the case."""
        t = '* %s\nread/avs/in.inp/mo\n' % self.name
        if self.S is not None:
            t += 'cmo/addatt/mo/s/vint/scalar/nnodes\ncmo/setatt/mo/s/1 0 0/0\n'
            t += ''.join('cmo/setatt/mo/s/%d %d 1/1\n' % (v + 1, v + 1)
                         for v in sorted(self.S))
            t += 'pset/p1/attribute/s/1,0,0/eq/1\n'
        t += self.pre + self.cmds
        if self.kind in TREE:
            # only the cells that were not refined further
            t += 'grid2grid/tree_to_fe/fe/mo\ncmo/select/fe\n'
        t += 'rmpoint/compress\n' + self.after
        t += 'dump/avs/out.inp/-def-\nfinish\n'
        return t


# ---- small helpers

def one(M):
    """The mesh with one material."""
    return M[0], M[1], [1] * len(M[1])


def field(P):
    """A smooth field, no two values equal, 1 to 3.5."""
    return [1.0 + 0.7 * x + 0.31 * y + 0.17 * z for x, y, z in P]


def moved(M, by, times=1.0):
    """The mesh scaled, then moved."""
    return [tuple(times * c + b for c, b in zip(p, by)) for p in M[0]], \
        M[1], M[2]


def ref(rule, typ, x, rng='1,0,0', how='exclusive', f='fld', i='linear'):
    """A refine command."""
    return 'refine/%s/%s/%s/%s/%s/%.12g,0.,0./%s\n' % (
        rule, f, i, typ, rng, x, how)


def outside(kind):
    """A test: is this place on the outside of the block or sheet?"""
    b = [(0, 0), (0, 2.2), (1, 0), (1, 2.)]
    if kind in ('tet', 'hex'):
        b += [(2, 0), (2, 2.)]
    return lambda p: any(abs(p[k] - v) < 1e-9 for k, v in b)


def hits(M, F, o):
    """The mean of the field over the old vertices o."""
    return sum(F[v] for v in o) / len(o)


# ---- checks (r: the finished run)

def made(want, F=None):
    """Exactly the vertices of want are new, and the field there is the
    mean over the old vertices each is made from."""
    def f(r):
        n, miss, more = r.compare(want)
        return ('new vertices: found, missing, not asked for',
                '%d, %d, %d (of %d)' % (n, miss, more, len(want)),
                n == len(want) and miss == more == 0)
    return f


def mean_field(want):
    """fld at each new vertex is the mean over the old ones."""
    def f(r):
        d = max([abs(v - hits(r.c.M, r.c.F, o)) for o, v in
                 r.at_new(want, 'fld')] or [0.0])
        return 'field at the new vertices, largest error', '%.1e' % d, \
            d < 1e-9 * max(abs(v) for v in r.c.F)
    return f


def sound(double=False):
    """The mesh is as good as before: the volume of each material, no
    cell turned over or flat, cells that match their neighbors. double:
    two vertices at one place are allowed, and counted."""
    def f(r):
        tree = r.c.kind in TREE
        bad, two = [], '0'
        for b in R.sound(r.c.kind, r.c.M, r.out[:3]):
            if 'in use' in b:
                two = b.split()[0]
                if not double:
                    bad.append(b)
            # a quadtree or octree has cells next to smaller ones
            elif not (tree and b.startswith('cells do not match')):
                bad.append(b)
        t = 'mesh: volumes, cells turned over, neighbors'
        if double:
            t += ' (%s places with 2 vertices)' % two
        return t, '; '.join(bad) or 'as before', not bad
    return f


def says(text, count=1):
    """LaGriT prints this line, count times (0: never)."""
    def f(r):
        n = sum(ln.strip() == text for ln in r.log.split('\n'))
        return 'prints "%s"' % text, '%d time%s' % (n, 's' * (n != 1)), \
            n == count
    return f


def unchanged(r):
    """The mesh is the one that was read."""
    same = len(r.out[1]) == len(r.c.M[1]) and all(
        a == b for a, b in zip(r.out[1], r.c.M[1]))
    return 'mesh unchanged', '%d cells' % len(r.out[1]), same


def nothing(why, error=True, tree=False):
    """The checks of a command that must do nothing: its message, once,
    and the mesh unchanged."""
    line = ('ERROR ' if error else '') + 'refine: did nothing, ' + why
    return [says(line)] + ([] if tree else [unchanged])


def types(kind):
    """itp1 of every vertex: 10 on the outside, 0 inside."""
    def f(r):
        out = outside(kind)
        n = sum((v == 10) != out(p) or v not in (0, 10)
                for p, v in zip(r.out[0], r.out[3]['itp1']))
        return 'vertices with the wrong itp1', '%d of %d' % (
            n, len(r.out[0])), n == 0
    return f


def split(r):
    """On the material interface every place has one vertex of each
    material, and elsewhere one vertex."""
    ids, mat = {}, {}
    for t, c in zip(r.out[1], r.out[2]):
        for i in t:
            k = tuple(round(v, 6) for v in r.out[0][i])
            ids.setdefault(k, set()).add(i)
            mat.setdefault(k, set()).add(c)
    face = [k for k in ids if len(mat[k]) > 1]
    n = sum(len(ids[k]) != len(mat[k]) for k in ids)
    return 'interface places not split into one vertex for each material', \
        '%d of %d' % (n, len(face)), n == 0 and len(face) > 0


def longest_edge(x):
    """No edge longer than x is left."""
    def f(r):
        v = max(math.dist(r.out[0][t[a]], r.out[0][t[b]])
                for t in r.out[1] for a, b in R.EDGES[r.c.kind])
        return 'longest edge left (at most %g)' % x, '%.4g' % v, v <= x
    return f


def new_where(test, what, some=True):
    """Every new vertex is where test says (and there are some)."""
    def f(r):
        new = r.new_places()
        n = sum(not test(p) for p in new)
        return 'new vertices, and those not ' + what, '%d, %d' % (
            len(new), n), n == 0 and (len(new) > 0) == some
    return f


def cells(n):
    """The number of cells after."""
    def f(r):
        return 'cells', '%d (expected %d)' % (len(r.out[1]), n), \
            len(r.out[1]) == n
    return f


def full(want, double=False):
    """The usual checks of a refined mesh."""
    return [made(want), sound(double), mean_field(want)]


# ---- what the words mean, for "What it does"

RULE = {'constant': 'the field is above %.4g at one of its vertices',
        'junction': 'the field crosses %.4g between its vertices',
        'delta': 'the field differs by more than %.4g between its ends',
        'maxsize': 'its size is above %.4g',
        'aspect': 'its aspect ratio is below %.4g',
        'lambda': 'its lambda is below %.4g'}
TYPE = {('tet', 'element'): 'cell (a new vertex at its center)',
        ('tet', 'face'): 'face (a new vertex at its center)',
        ('tet', 'edge'): 'edge', ('tri', 'edge'): 'edge',
        ('tet', 'faceedge'): 'face (all three edges are split)',
        ('tet', 'tetedge'): 'tet (all six edges are split)',
        ('tri', 'element'): 'triangle (all three edges are split)',
        ('tri', 'tetedge'): 'triangle (all three edges are split)',
        ('tri', 'face'): 'edge (the faces of a triangle are its edges)',
        ('tri', 'faceedge'): 'edge (the faces of a triangle are its edges)',
        ('quad', 'element'): 'quad (cut into 4)',
        ('hex', 'element'): 'hex (cut into 8)'}


def combinations():
    """(a) which cells, faces and edges each criterion picks, (b) what each
    refine type does with them: every pair that the manual allows."""
    ok = {'constant': {k: TYPES for k in ('tri', 'tet')},
          'delta': {k: ('edge',) for k in ('tri', 'tet')},
          'aspect': {'tri': ('element',), 'tet': ('element', 'face')},
          'lambda': {'tri': ('element', 'edge'),
                     'tet': ('element', 'face', 'edge')}}
    for r in ('constant', 'junction', 'maxsize'):
        ok[r] = dict(ok['constant'], quad=('element',), hex=('element',))
    for rule in ('constant', 'junction', 'delta', 'maxsize', 'aspect',
                 'lambda'):
        for kind, types_ in ok[rule].items():
            M = one(R.mesh(kind))
            F = field(M[0])
            for typ in types_:
                x = R.threshold(kind, rule, typ, M, F)
                w = R.expected(kind, M, F, rule, x, typ)
                what = TYPE[kind, typ]
                size = ''
                if rule == 'maxsize':
                    if kind == 'tri' and typ == 'face':
                        what = 'triangle (all three edges are split)'
                    size = (' The size is %s.' % (
                        'the longest edge' if typ in ('faceedge', 'tetedge')
                        else {'edge': 'the length'}.get(typ) or (
                            'the volume' if typ == 'element' and kind in (
                                'tet', 'hex') else 'the area')))
                Case('%s_%s_%s' % (rule, kind, typ), 'refine / %s / %s on a '
                     '%s mesh: refines each %s where %s.%s The new vertices '
                     'are compared with the rule worked out in Python; about '
                     'half of the cells, faces or edges meet it.' % (
                         rule, typ, kind, what, RULE[rule] % x, size),
                     kind, ref(rule, typ, x), full(w), M, F, want=w)


def point_sets():
    """The point set: exclusive (all vertices of the edge, face or cell)
    and inclusive (at least one), a set with volume and a surface."""
    for kind in ('tri', 'tet', 'quad', 'hex'):
        M = one(R.mesh(kind))
        F = field(M[0])
        body = {i for i, p in enumerate(M[0]) if p[0] < 1.1 and p[1] < 1.0}
        k = 2 if kind == 'tet' else 1
        side = {i for i, p in enumerate(M[0]) if p[k] == 0.0}
        for tag, S in (('block', body), ('side', side)):
            if kind in TREE and tag == 'side':
                continue
            for typ in TYPES if kind in ('tri', 'tet') else ('element',):
                for how in ('exclusive', 'inclusive'):
                    w = R.expected(kind, M, F, 'constant', -1.0, typ, S,
                                   how == 'inclusive')
                    c = full(w)
                    if not w:
                        c = nothing('no cell meets the criterion', False)
                    Case('pset_%s_%s_%s_%s' % (kind, tag, typ, how),
                         'A point set (red dots: %s) with %s: each %s with %s '
                         'is refined, and nothing else. The field is above '
                         'the value everywhere, so only the set decides.' % (
                             'the vertices of one block of cells'
                             if tag == 'block' else 'one side of the mesh, '
                             'which holds no whole cell',
                             how, TYPE[kind, typ].split(' (')[0],
                             'at least one vertex in the set'
                             if how == 'inclusive' else 'all of its vertices '
                             'in the set'), kind,
                         ref('constant', typ, -1., 'pset,get,p1', how), c, M,
                         F, S, want=w)


def materials():
    """itp1 of the new vertices, and new vertices on an interface."""
    for kind in ('tri', 'tet'):
        for typ in TYPES:
            M = one(R.mesh(kind))
            n = len(M[0])
            F = [(7 * i % n) / n for i in range(n)]
            w = R.expected(kind, M, F, 'constant', .7, typ)
            Case('itp_%s_%s' % (kind, typ), 'The type itp1 of the new '
                 'vertices, one material: 10 on the outside, 0 inside. The '
                 'field jumps about, so that the order in which the new '
                 'vertices are asked for and made differ.', kind,
                 ref('constant', typ, .7), full(w) + [types(kind)], M, F,
                 pre='resetpts/itp\n', want=w)
            M = R.mesh(kind)
            F = field(M[0])
            w = R.expected(kind, M, F, 'constant', -1., typ)
            Case('interface_%s_%s' % (kind, typ), 'Two materials (blue and '
                 'orange) after settets, which puts one vertex for each '
                 'material at every place on the interface. Every %s is '
                 'refined: the new vertices on the interface are split in '
                 'the same way.' % TYPE[kind, typ].split(' (')[0], kind,
                 ref('constant', typ, -1.),
                 [made(w), sound(True), split], M, F,
                 pre='resetpts/itp\nsettets/parents\n', want=w)


def far_away():
    """The same answer for any unit of length and far from the origin."""
    for kind in ('tri', 'tet'):
        for rule, typ in (('lambda', 'element'), ('aspect', 'element'),
                          ('lambda', 'face'), ('constant', 'edge'),
                          ('maxsize', 'edge')):
            if kind == 'tri' and typ == 'face':
                continue
            M = one(R.mesh(kind))
            F = field(M[0])
            x = R.threshold(kind, rule, typ, M, F)
            for tag, by, s in (('small', (0, 0, 0), 1e-3),
                               ('large', (0, 0, 0), 1e3),
                               ('utm', (5e5, 4.1e6, 1500.), 100.)):
                if rule in ('constant', 'maxsize') and tag != 'utm':
                    continue
                M1 = moved(M, by, s)
                x1 = x * s if rule == 'maxsize' else x
                w = R.expected(kind, M, F, rule, x, typ)
                w = {o: R.mean([M1[0][v] for v in o]) for o in w}
                Case('%s_%s_%s_%s' % (tag, kind, rule, typ), {
                    'small': 'The mesh 1000 times smaller',
                    'large': 'The mesh 1000 times larger',
                    'utm': 'The mesh 100 times larger, at UTM coordinates '
                    '(5e5, 4.1e6)'}[tag] + ': %s / %s refines the same %ss '
                     'as in %s_%s_%s.' % (
                         rule, typ, TYPE[kind, typ].split(' (')[0], rule,
                         kind, typ), kind, ref(rule, typ, x1), full(w), M1,
                     F, want=w)


def fields():
    """log and asinh, an integer field, a constant one."""
    M = one(R.mesh('tri'))
    F = [10. ** (2 * v - 2) for v in field(M[0])]
    w = R.expected('tri', M, F, 'constant', 25., 'edge')
    Case('field_log', 'constant with log: log(field) is compared with the '
         'value. The value 3.2189 = log(25) refines the edges where the '
         'field is above 25 (the manual\'s example).', 'tri',
         ref('constant', 'edge', math.log(25.), i='log'), full(w), M, F,
         want=w)
    w = R.expected('tri', M, [math.log(v) for v in F], 'delta', math.log(6.),
                   'edge')
    Case('field_log_delta', 'delta with log and the value log(6): the edges '
         'along which the field grows more than 6 times.', 'tri',
         ref('delta', 'edge', math.log(6.), i='log'), full(w), M, F, want=w)
    w = R.expected('tri', M, F, 'constant', math.sinh(3.), 'edge')
    Case('field_asinh', 'constant with asinh: asinh(field) is compared with '
         'the value 3, so the field with sinh(3) = 10.02.', 'tri',
         ref('constant', 'edge', 3., i='asinh'), full(w), M, F, want=w)
    F1 = field(M[0])
    w = R.expected('tri', M, F1, 'constant', 2., 'edge')
    Case('field_sinh', 'An unknown word for the interpolation (sinh): a '
         'WARNING, and the field is used as it is.', 'tri',
         ref('constant', 'edge', 2., i='sinh'), full(w) + [says(
             'WARNING refine: not linear, log or asinh, linear used: sinh')],
         M, F1, want=w)
    w = R.expected('tri', M, F1, 'constant', 0., 'edge')
    Case('field_no_value', 'No value given: a WARNING, and 0 is used.', 'tri',
         'refine/constant/fld/linear/edge/1,0,0\n', full(w) + [says(
             'WARNING refine: no value given, 0 is used')], M, F1, want=w)
    n = [float(i % 3) for i in range(9)]
    w = R.expected('tri', M, n, 'constant', 1.5, 'element')
    Case('field_integer', 'An integer attribute as the field.', 'tri',
         ref('constant', 'element', 1.5, f='num'), [made(w), sound()], M, n,
         pre='cmo/addatt/mo/num/vint/scalar/nnodes\n'
         'cmo/copyatt/mo/mo/num/fld\n', want=w)
    for typ in ('element', 'face', 'edge'):
        Case('field_constant_%s' % typ, 'lambda / %s with a field that is 1 '
             'everywhere: its gradient is 0, lambda is infinite, and nothing '
             'is refined, however large the value.' % typ, 'tet',
             ref('lambda', typ, 1e6), nothing('no %s meets the criterion' % {
                 'element': 'cell'}.get(typ, typ), False), None, [1.] * 27)


def longest_edges():
    """rivara (3 kinds) and cel."""
    for kind in ('tri', 'tet'):
        M = one(R.mesh(kind))
        S = {i for i, p in enumerate(M[0]) if p[0] < 1.1 and p[1] < 1.0}
        out = outside(kind)
        near = (lambda p: p[0] < 1.0 + 1e-9 and p[1] < 0.9 + 1e-9)
        for m in ('rivara', 'cel', 'rivara_boundary', 'rivara_truncated'):
            about = {'rivara': 'edges longer than 0.8 are split, always the '
                     'longest edge of every cell around it, until none is '
                     'left',
                     'cel': 'the same as rivara, with recon after it',
                     'rivara_boundary': 'only edges on the outside are split',
                     'rivara_truncated': 'only edges in the point set (red '
                     'dots) are split'}[m]
            c = [sound()]
            if m in ('rivara', 'cel'):
                c.append(longest_edge(.8))
            if m == 'rivara_boundary':
                c.append(new_where(out, 'on the outside'))
            if m == 'rivara_truncated':
                c.append(new_where(near, 'in the block of the set'))
            t = m == 'rivara_truncated'
            Case('%s_%s' % (m, kind), '%s on a %s mesh: %s.' % (
                m, kind, about), kind, 'refine/%s///edge/%s/.8///exclusive\n'
                 % (m, 'pset,get,p1' if t else '1,0,0'), c, M,
                 S=S if t else None)
        Case('cel_%s_pset' % kind, 'cel with a point set (red dots): only '
             'edges between vertices of the set, old or new, are split.',
             kind, 'refine/cel///edge/pset,get,p1/.8/\n',
             [sound(), new_where(near, 'in the block of the set')], M, S=S)


def lists():
    """edge_list, element sets, roughness, interface, spawn."""
    for kind in ('tri', 'tet'):
        M = one(R.mesh(kind))
        w = {(a, b): R.mean([M[0][a], M[0][b]]) for a, b in (
            (0, 1), (3, 4), (7, 8))}
        Case('edge_list_' + kind, 'Three edges, given by their ends, are '
             'split. On the small triangle mesh, with fewer cells than '
             'vertices, this wrote past the end of an array.', kind,
             'refine/edge_list///edge/1 2 4 5 8 9\n', full(w), M, want=w)
        Case('edge_list_%s_none' % kind, 'Two vertices that no edge joins, '
             'and a vertex number that is not in the mesh.', kind,
             'refine/edge_list///edge/1 9 1 900\n',
             nothing('no such edge', False), M)
    for kind in ('tri', 'tet', 'quad', 'hex'):
        M = one(R.mesh(kind))
        F = field(M[0])
        w = R.expected(kind, M, F, 'constant', -1., 'element', set(M[1][0]))
        Case('eltset_' + kind, 'refine / eltset with cell 1.', kind,
             'refine/eltset/eltset,get,e1\n', full(w), M, F,
             pre='cmo/addatt/mo/e/vint/scalar/nelements\ncmo/setatt/mo/e/1 0 '
             '0/0\ncmo/setatt/mo/e/1 1 1/1\neltset/e1/e/eq/1\n', want=w)

    # a sheet bent by 90 degrees at x = 2
    P, T, C = R.mesh('tri', [0., .5, 1., 1.5, 2., 2.5, 3.], [0., .5, 1.])
    M = ([(x, y, 0.) if x <= 2 else (2., y, x - 2) for x, y, z in P], T,
         [1] * len(T))
    S = {i for i, p in enumerate(M[0]) if p[0] <= 1.}
    Case('roughness_bend', 'A sheet bent by 90 degrees. roughness splits '
         'edges whose one end is more than 0.1 from the plane through the '
         'other end normal to its synthetic normal: only the edges that '
         'touch the bend.', 'tri', 'refine/roughness///edge/1,0,0/.1//'
         'exclusive\n', [new_where(lambda p: p[0] >= 1.5, 'next to the '
                                   'bend')], M, [1.] * len(P))
    Case('roughness_pset', 'The same with a point set (red dots) in the flat '
         'part, away from the bend: nothing to split. The vertices 1 to N '
         'were used in place of the set.', 'tri',
         'refine/roughness///edge/pset,get,p1/.1//exclusive\n',
         nothing('no edge meets the criterion', False), M, [1.] * len(P), S)

    # three layers of materials: all vertices of the middle are on interfaces
    P, T, C = R.mesh('tet', zs=(0., 1., 1.4, 2.4))
    n = len(C) // 3
    M = (P, T, [1] * n + [2] * n + [3] * n)

    def locked(r):
        """Tets with all vertices on the two interfaces."""
        k = sum(all(abs(r.out[0][i][2] - 1.) < 1e-9 or
                    abs(r.out[0][i][2] - 1.4) < 1e-9 for i in t)
                for t in r.out[1])
        return 'tets with all vertices on interfaces (before: %d)' % n, k, \
            k == 0
    for word in ('interface', 'intrface'):
        Case(word + '_tet', 'Three layers of materials, the middle one a '
             'single cell thick: all its vertices are on interfaces. '
             'refine / %s splits edges that cross it, so that every tet '
             'gets a vertex inside.' % word, 'tet',
             'refine/%s///edge/1,0,0\n' % word,
             [sound(True), locked, new_where(
                 lambda p: 1. < p[2] < 1.4, 'inside the middle layer')], M,
             pre='resetpts/itp\n')
    # spawn: from the middle vertex toward one of its neighbors
    M = one(R.mesh('tet'))
    a = 13
    b = next(t for t in M[1] if a in t)
    b = next(i for i in b if i != a and i != 0)
    q = tuple(.45 * M[0][b][k] + .55 * M[0][a][k] + .02 for k in range(3))
    at = ''.join('cmo/addatt/mo/%s/vdouble/scalar/nnodes\ncmo/setatt/mo/%s/1 '
                 '0 0/%.9f\n' % (n_, n_, v) for n_, v in zip(
                     ('xn', 'yn', 'zn'), q))
    Case('spawn_tet', 'spawn: the edge from the vertex in the middle that is '
         'closest to the wanted place is split, and the new vertex moved '
         'there.', 'tet', 'refine/spawn///edge/14,14,1/xn/yn/zn\n',
         [new_where(lambda p: math.dist(p, q) < 1e-8, 'at the place asked '
                    'for'), sound()], M, pre=at)


def octree():
    """amr: how a hex or a quad is cut."""
    # prd_choice: the directions (0 x, 1 y, 2 z) that are cut
    cut = {'quad': {'0': (0, 1), '1': (0,), '2': (1,), '3': (0, 1),
                    '12': (0, 1), '123': (0, 1), '1.0': (0,)},
           'hex': {'0': (0, 1, 2), '1': (0,), '2': (1,), '3': (2,),
                   '12': (0, 1), '13': (0, 2), '23': (1, 2),
                   '123': (0, 1, 2), '12.0': (0, 1)}}

    def cutting(kind, d):
        """Every cell has half the size in the directions d."""
        n = 2 if kind == 'quad' else 3

        def f(r):
            def sizes(m):
                return sorted(tuple(round(max(m[0][i][k] for i in t) - min(
                    m[0][i][k] for i in t), 9) for k in range(n))
                    for t in m[1])
            want = sorted(tuple(round(s / (2 if k in d else 1), 9)
                                for k, s in enumerate(t))
                          for t in sizes(r.c.M) for _ in range(2 ** len(d)))
            return 'cells cut in half in %s' % ' and '.join(
                'xyz'[k] for k in d), '%d cells, %d before' % (
                    len(r.out[1]), len(r.c.M[1])), sizes(r.out) == want
        return f
    for kind in ('quad', 'hex'):
        M = one(R.mesh(kind))
        for c, d in cut[kind].items():
            Case('amr_%s_%s' % (kind, c.replace('.', 'p')), 'amr %s: every '
                 '%s is cut in %s%s.' % (c, kind, ' and '.join(
                     'xyz'[k] for k in d), ' (a real number that is whole '
                     'counts)' if '.' in c else ''), kind,
                 ref('constant', 'element', -1.)[:-1] + '/amr %s\n' % c,
                 [cutting(kind, d), sound()], M)
        Case('amr_%s_twice' % kind, 'The cells of one block refined twice: '
             'only the smallest cells at the corner have level 2.', kind,
             ref('constant', 'element', -1., 'pset,get,p1') +
             'pset/p2/geom/xyz/1,0,0/0.,0.,0./0.51,0.46,0.56\n' +
             ref('constant', 'element', -1., 'pset,get,p2'),
             [sound(), cells(len(M[1]) + 2 * (2 ** (2 if kind == 'quad'
                                                    else 3) - 1))],
             M, S=set(M[1][0]))


def add_vertices():
    """addpts: a new vertex in a cell, on a face, on an edge."""
    for kind in ('tri', 'tet'):
        M = one(R.mesh(kind))
        # (recon runs first and after: the number of cells can change)
        t = M[1][0]
        q = [M[0][i] for i in t]
        spot = {'element': q, 'face': [q[i] for i in R.FACES[kind][0]]
                if kind == 'tet' else None,
                'edge': [q[i] for i in R.EDGES[kind][0]], 'vertex': q[2:3]}

        def add(p):
            v = ' '.join('%.15g' % c for c in p)
            k = len(M[0]) + 1
            return ('cmo/create/n\ncreatepts/xyz/1 1 1/%s/%s/1 1 1\ncopypts/'
                    'mo/n\ncmo/select/mo\ncmo/setatt/mo/imt/%d %d 1/1\npset/'
                    'pn/seq/%d %d 1\n' % (v, v, k, k, k, k))
        for where in ('element', 'face', 'edge', 'vertex'):
            if spot[where] is None:
                continue
            p = R.mean(spot[where])
            for typ in ('element', 'face', 'edge'):
                if where != 'vertex' and typ != where:
                    continue
                w = {} if where == 'vertex' else {(0,): p}
                c = [made(w), sound()]
                if where == 'vertex':
                    c += [says('refine: did nothing, no new vertex lies ' + {
                        'element': 'inside a cell', 'face': 'on a face',
                        'edge': 'on an edge'}[typ])]
                Case('addpts_%s_%s%s' % (kind, typ, '_again' if where ==
                                         'vertex' else ''), {
                    'element': 'A new vertex inside a cell.',
                    'face': 'A new vertex on a face.',
                    'edge': 'A new vertex on an edge.',
                    'vertex': 'A new vertex where the mesh already has one: '
                    'it must not be added again (with edge on tets it made 6 '
                    'flat cells).'}[where], kind,
                     'refine/addpts///%s/pset,get,pn/\n' % typ, c, M,
                     pre=add(p), want=w)
        Case('addpts_%s_wrong_type' % kind, 'A new vertex inside a cell, but '
             'the refine type is edge: nothing is done, and it is said.',
             kind, 'refine/addpts///edge/pset,get,pn/\n',
             [says('refine: did nothing, no new vertex lies on an edge'),
              cells(len(M[1]))], M, pre=add(R.mean(q)))


def shapes():
    """Decks for single mistakes, and random parts of a mesh."""
    P = [(0., 0., 0.), (2., 0., 0.), (0., 2., 0.), (2.2, 2., 0.),
         (.8, -1.5, 0.)]
    M = (P, [(0, 1, 2), (1, 3, 2), (0, 4, 1)], [1] * 3)
    F = [0., 0., 0., 1., 1.]
    w = R.expected('tri', M, F, 'constant', .5, 'element')
    Case('two_edges_of_a_neighbor', 'Cells 2 and 3 are refined; their '
         'neighbor, cell 1, gets new vertices on edges 1 and 3. Its new '
         'triangles overlapped.', 'tri', ref('constant', 'element', .5),
         full(w), M, F, want=w)
    # 140 triangles around a vertex
    n = 140
    P = [(0., 0., 0.)] + [(math.cos(2 * math.pi * i / n),
                           math.sin(2 * math.pi * i / n), 0.)
                          for i in range(n)]
    M = (P, [(0, 1 + i, 1 + (i + 1) % n) for i in range(n)], [1] * n)
    F = [1.] + [0.] * n
    w = R.expected('tri', M, F, 'constant', .5, 'edge')
    Case('many_cells_at_a_vertex', 'A vertex with 140 triangles: all edges '
         'at it are split.', 'tri', ref('constant', 'edge', .5), full(w), M,
         F, want=w)
    for kind in ('tri', 'tet', 'quad', 'hex'):
        for typ in TYPES if kind in ('tri', 'tet') else ('element',):
            if kind == 'tri' and typ in ('face', 'faceedge'):
                continue
            for s in range(3):
                rnd = random.Random('%s %s %d' % (kind, typ, s))
                M = one(R.mesh(kind))
                if kind in ('tri', 'tet'):
                    # move each coordinate that is not on the outside
                    e = (2.2, 2., 2.)
                    M = ([tuple(c + rnd.uniform(-.15, .15) * (
                        c not in (0., e[k]) and (k < 2 or kind == 'tet'))
                        for k, c in enumerate(p)) for p in M[0]],) + M[1:]
                F = [rnd.random() for _ in M[0]]
                w, x = {}, .9
                while not w:
                    x = rnd.uniform(.5, .95)
                    w = R.expected(kind, M, F, 'constant', x, typ)
                Case('random_%s_%s_%d' % (kind, typ, s + 1), 'A random field '
                     'on a mesh with moved vertices: random %ss are refined, '
                     'so that their neighbors get new vertices on any one, '
                     'two or more edges or faces.' % TYPE[kind, typ].split(
                         ' (')[0], kind, ref('constant', typ, x), full(w), M,
                     F, want=w)


def uneven():
    """Triangles of very different sizes, about 1 to 20."""
    n, s = 0, 0
    while n < 4:
        s += 1
        rnd = random.Random('uneven %d' % s)
        M = one(R.mesh('tri', (0., 1., 2.2, 3.), (0., .3, 1.)))
        P = [(100 * (6 * a + rnd.uniform(-1.2, 1.2) * (0 < a < 3)),
              100 * (b + rnd.uniform(-.2, .2) * (0 < b < 1)), 0.)
             for a, b, _ in M[0]]
        M = (P,) + M[1:]
        if min(R.size('tri', [P[i] for i in t]) for t in M[1]) < 10:
            continue                        # a triangle turned over
        F = [rnd.random() for _ in P]
        w = R.expected('tri', M, F, 'constant', .3, 'edge')
        n += 1
        Case('uneven_tri_edge_%d' % n, 'Long, thin triangles of very '
             'different sizes, most edges split. A triangle with two or '
             'three new vertices is cut more than once; the piece for the '
             'next vertex was looked for by position, with a tolerance, and '
             'not always found: vertices were lost and triangles turned '
             'over.', 'tri', ref('constant', 'edge', .3), full(w), M, F,
             want=w)


def two_dim():
    """refine2d."""
    M = one(R.mesh('tri'))
    F = field(M[0])
    w = R.expected('tri', M, F, 'constant', -1., 'element')
    Case('refine2d_tri', 'refine2d: every triangle is cut into 4.', 'tri',
         'refine2d\n', full(w), M, F, want=w)
    Case('refine2d_tri_twice', 'refine2d twice: 16 triangles from each.',
         'tri', 'refine2d\nrefine2d\n', [cells(128), sound()], M, F)
    for kind in ('quad', 'tet'):
        c = Case('refine2d_' + kind, 'refine2d on a %s mesh: refused (it '
                 'wrote past the end of an array).' % kind, kind,
                 'refine2d\n', [says('ERROR refine2d: did nothing, works '
                                     'only on tri meshes'), unchanged])
        c.kind_tree = False


def refused():
    """Commands that must do nothing, and say why."""
    def many(name, about, kind, list_):
        """One deck with many commands: every message, and the mesh as it
        was. list_: (command, reason)."""
        n = {}
        for _, w in list_:
            n[w] = n.get(w, 0) + 1
        Case(name, about, kind, ''.join(c + '\n' for c, _ in list_),
             [says('ERROR refine: did nothing, ' + w, k)
              for w, k in n.items()] + [unchanged],
             one(R.mesh(kind)))
    c = lambda m, t, x='.5': (  # noqa: E731
        'refine/%s/fld/linear/%s/1,0,0/%s,0.,0./exclusive' % (m, t, x))
    e = 'refine/%s///edge/1,0,0/.8'
    many('refused_methods', 'Words that are not a method or a refine type, '
         'and methods that are no longer supported.', 'tet', [
             ('refine', 'no method given'),
             ('refine/constant', 'no refine type given'),
             (c('nomethod', 'edge'), 'no such method: nomethod'),
             (e % 'rivera', 'no such method: rivera'),
             (e % 'rivera_truncated', 'no such method: rivera_truncated'),
             (c('constant', 'notype'), 'no such refine type: notype'),
             (c('minsize', 'edge'), 'minsize is no longer supported'),
             (c('lambdade', 'edge'), 'lambdade is no longer supported'),
             (c('rmelements', 'element'),
              'rmelements is no longer supported')])
    r3 = ('rivara', 'rivara_boundary', 'rivara_truncated', 'cel')
    many('refused_types_tet', 'Every method with a refine type that it does '
         'not have, on tets.', 'tet', [
             (c('delta', t), 'delta works only with edge')
             for t in TYPES if t != 'edge'] + [
             (c('aspect', t), 'aspect works only with element or face')
             for t in ('edge', 'faceedge', 'tetedge')] + [
             (c('lambda', t), 'lambda works only with element, face or edge')
             for t in ('faceedge', 'tetedge')] + [
             ('refine/%s///element/1,0,0/.8' % m, m + ' works only with edge')
             for m in r3])
    many('refused_types_tri', 'The same on triangles, and spawn and '
         'interface, which need tets (spawn stopped LaGriT).', 'tri', [
             (c('delta', t), 'delta works only with edge')
             for t in TYPES if t != 'edge'] + [
             (c('aspect', t), 'aspect works only with element on tri meshes')
             for t in TYPES if t != 'element'] + [
             (c('lambda', t), 'lambda works only with element or edge on tri '
              'meshes') for t in ('face', 'faceedge', 'tetedge')] + [
             ('refine/spawn///edge/1,1,1/fld/fld/fld',
              'spawn works only on tet meshes'),
             ('refine/interface///edge/1,0,0',
              'interface works only on tet meshes')])
    for kind in TREE:
        many('refused_' + kind, 'On a %s mesh only element works, with '
             'constant, junction and maxsize; and an amr number that has no '
             'meaning (amr 7 lost every hex).' % kind, kind, [
                 (c(m, t), 'only element works on %s meshes' % kind)
                 for m in ('constant', 'junction', 'maxsize')
                 for t in TYPES if t != 'element'] + [
                 (c(m, t), m + ' works only on tri and tet meshes')
                 for m, t in (('delta', 'edge'), ('aspect', 'element'),
                              ('lambda', 'element'))] + [
                 (e % m, m + ' works only on tri and tet meshes')
                 for m in r3] + [
                 ('refine/addpts///element/1,0,0',
                  'addpts works only on tri and tet meshes'),
                 ('refine/edge_list///edge/1 2',
                  'edge_list works only on tri and tet meshes')] + [
                 (c('constant', 'element', '-1.') + '/amr %s' % a,
                  'amr must be 0, 1, 2, 3, 12, 13, 23 or 123')
                 for a in ('7', '21', '1.5', '-1')])
    many('refused_fields', 'Fields that the criterion cannot use: a cell '
         'attribute (its values were read by vertex number), one that does '
         'not exist, none, three values at each vertex.', 'tri', [
             (c('constant', t).replace('fld', 'itetclr'),
              'itetclr is not a vertex attribute') for t in TYPES] + [
             (c('constant', 'edge').replace('fld', 'nofld'),
              'no such attribute: nofld'),
             ('refine/constant///edge/1,0,0/.5', 'constant needs a field')])
    Case('field_not_used', 'maxsize and aspect do not look at a field: with '
         'a cell attribute there they work as with none.', 'tri',
         ref('maxsize', 'edge', 1.3, f='itetclr'), full(R.expected(
             'tri', one(R.mesh('tri')), [0.] * 9, 'maxsize', 1.3, 'edge')),
         want=R.expected('tri', one(R.mesh('tri')), [0.] * 9, 'maxsize', 1.3,
                         'edge'))
    Case('empty_set', 'A point set that does not exist: nothing is done, and '
         'it is said.', 'tet', ref('constant', 'edge', -1., 'pset,get,none'),
         nothing('the vertex set is empty', False))
    for typ, w in (('element', 'cell'), ('face', 'face'), ('edge', 'edge'),
                   ('faceedge', 'face'), ('tetedge', 'cell')):
        Case('none_meets_' + typ, 'A value that the field reaches nowhere: '
             'nothing is done, and it is said (%s).' % typ, 'tet',
             ref('constant', typ, 99.),
             nothing('no %s meets the criterion' % w, False))
    Case('none_meets_rivara', 'rivara with no edge as long as the value.',
         'tri', 'refine/rivara///edge/1,0,0/50.\n',
         nothing('no edge meets the criterion', False))


for _g in (combinations, point_sets, fields, materials, far_away, shapes, uneven,
           longest_edges, lists, octree, add_vertices, two_dim, refused):
    _g()


def main():
    work = sys.argv[1]
    for c in CASES:
        d = os.path.join(work, c.name)
        os.makedirs(d, exist_ok=True)
        R.write_avs(d + '/in.inp', c.kind, *c.M, {'fld': c.F})
        with open(d + '/in.lgi', 'w') as f:
            f.write(c.deck())
    print('%d cases' % len(CASES))


if __name__ == '__main__':
    main()
