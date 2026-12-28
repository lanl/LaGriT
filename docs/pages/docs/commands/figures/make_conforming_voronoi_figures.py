"""make_conforming_voronoi_figures.py [LAGRIT]: the figures of
createpts/createpts_conforming_voronoi.md and condition_voronoi.svg of
CONDITION.md. Python 3 standard library.

  conforming_voronoi_why.svg     the cells of three meshes at a contact
  conforming_voronoi_disks.svg   how the vertices are placed
  conforming_voronoi_layers.svg  the first 2D example
  conforming_voronoi_tunnel.svg  the second one
  conforming_voronoi_pinch.svg   the 3D example
  condition_voronoi.svg          a layer that gets thin, without and with
                                 condition

The decks are those of test/suite/test_conforming_voronoi (make_cvor.py).
LAGRIT (default: build/lagrit) runs them in a temporary folder. It takes
about 3 minutes.
"""
import math
import os
import struct
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, *['..'] * 5))
SUITE = os.path.join(ROOT, 'test', 'suite')
sys.path[:0] = [os.path.join(SUITE, x) for x in (
    'test_conforming_voronoi', 'cv_dual_tools')]
import cvorlib as V  # noqa: E402
import make_cvor as M  # noqa: E402
from svgdraw import Svg  # noqa: E402

COLORS = {1: '#8ecae6', 2: '#ffd166', 3: '#a8dba8', 4: '#f4a6a6'}
EDGE = '#4a5a66'
BLUE, RED = '#1f5f8b', '#c0392b'


def run(lagrit, deck):
    """Run a list of commands in the current folder."""
    out = subprocess.run([lagrit], input='\n'.join(deck + ['finish', '']),
                         capture_output=True, text=True, check=True).stdout
    if 'ERROR' in out:
        sys.exit(out[out.index('ERROR'):][:500])


def cells(X, use, box, size):
    """The Voronoi cells of the vertices use, inside box = (x, y)."""
    near = V.neighbors(X, size)
    for i in use:
        P = [(p[0] - X[i][0], p[1] - X[i][1])
             for p in V.cell2(X, near, i, 8 * max(box))]
        for a, b, c in ((1, 0, box[0] - X[i][0]), (-1, 0, X[i][0]),
                        (0, 1, box[1] - X[i][1]), (0, -1, X[i][1])):
            P = V.clip(P, a, b, c)
        if len(P) > 2:
            yield i, [(p[0] + X[i][0], p[1] + X[i][1]) for p in P]


def draw(s, X, m, ghost, box, x0, y0, f, dots=False):
    """The cells of a 2D mesh; dots: the vertices too."""
    use = [i for i in range(len(X)) if m[i] != ghost]
    for i, P in cells(X, use, box, box[0] / 20):
        s.polygon([(x0 + f * x, y0 + f * (box[1] - y)) for x, y in P],
                  fill=COLORS[m[i]], stroke=EDGE, width=0.5)
    for i in use if dots else ():
        s.circle(x0 + f * X[i][0], y0 + f * (box[1] - X[i][1]), 1.3,
                 fill='#222')


def why(lagrit):
    """Three meshes of the contact that dips by 20 degrees."""
    a, b = 25 - M.DIP, M.DIP / 50
    grid, moved = M.plain()['grid'], M.plain()['moved']
    V.write_avs('dip.inp', *M.MODELS['dip']())
    run(lagrit, M.mesh('dip', 'h, 5.', 3))
    X, m = V.read_seeds('dip_s.inp')
    s = Svg(760, 1190)
    f = 7.2
    n = sum(u != 3 for u in m)
    for k, (P, mat, title) in enumerate((
            (grid, lambda x, y: 1 if y < a + b * x else 2,
             'A grid (231 cells): the contact is a staircase'),
            (moved, lambda x, y: 1 if y < a + b * x - 1e-9 else 2,
             'Vertices on the contact (231 cells): their cells are in both '
             'materials'),
            (None, None, 'Conforming (%d cells): the faces of the cells are '
             'on the contact' % n))):
        y0 = 30 + 395 * k
        s.text(20, y0 - 9, title, size=15, bold=True)
        if P:
            draw(s, P, [mat(*p) for p in P], 0, (100., 50.), 20, y0, f, True)
        else:
            draw(s, X, m, 3, (100., 50.), 20, y0, f, True)
        s.line(20, y0 + f * (50 - a), 740, y0 + f * (50 - a - 100 * b), RED,
               2.0)
    s.save(os.path.join(HERE, 'conforming_voronoi_why.svg'))


def disks():
    """Disks along a contact; their crossings; the cells of these."""
    C = [(1.05 * k, 1.0) for k in range(-2, 11)]
    r = 0.8
    h = math.sqrt(r * r - 0.525 ** 2)
    up = [(x + 0.525, 1.0 + h) for x, _ in C]
    down = [(x + 0.525, 1.0 - h) for x, _ in C]
    s = Svg(760, 480)
    f = 88.0
    for k, title in enumerate((
            'Disks with their centers on the contact. Where two of them '
            'cross: a pair of vertices',
            'The Voronoi cells of the pairs: the contact is the face '
            'between them')):
        y0 = 30 + 235 * k

        def at(p):
            """to the picture"""
            return 20 + f * p[0], y0 + f * (2.15 - p[1])
        s.text(20, y0 - 9, title, size=15, bold=True)
        if k:
            for x, u in [(p, 2) for p in up] + [(p, 1) for p in down]:
                lo, hi = x[0] - 0.525, x[0] + 0.525
                lo, hi = max(lo, 0.0), min(hi, 8.18)
                if lo < hi:
                    y = (1.0, 2.1) if u == 2 else (-0.1, 1.0)
                    s.polygon([at(p) for p in (
                        (lo, y[0]), (hi, y[0]), (hi, y[1]), (lo, y[1]))],
                        fill=COLORS[u], stroke=EDGE, width=0.8)
        else:
            for u, y in ((2, (1.0, 2.1)), (1, (-0.1, 1.0))):
                s.polygon([at(p) for p in ((0, y[0]), (8.18, y[0]),
                                           (8.18, y[1]), (0, y[1]))],
                          fill=COLORS[u], opacity=0.45)
            for c in C:
                if 0.8 <= c[0] <= 7.4:
                    s.circle(*at(c), f * r, fill='none', stroke=BLUE,
                             width=1.3)
                    s.circle(*at(c), 2.5, fill=BLUE)
        s.line(*at((0, 1.0)), *at((8.18, 1.0)), RED, 2.0)
        for p in up + down:
            if 1.0 < p[0] < 7.2:
                s.circle(*at(p), 4, fill='#222')
    s.save(os.path.join(HERE, 'conforming_voronoi_disks.svg'))


def window(s, X, m, ghost, lo, size, x0, y0, f):
    """The part of a 2D mesh that starts at lo and is that large"""
    N = [i for i, p in enumerate(X) if all(
        lo[k] - size[k] < p[k] < lo[k] + 2 * size[k] for k in (0, 1))]
    Y = [(X[i][0] - lo[0], X[i][1] - lo[1]) for i in N]
    use = [k for k, i in enumerate(N) if m[i] != ghost]
    for k, P in cells(Y, use, size, size[0] / 20):
        s.polygon([(x0 + f * x, y0 + f * (size[1] - y)) for x, y in P],
                  fill=COLORS[m[N[k]]], stroke=EDGE, width=0.5)


def front(s, path, x0, y0, f, top):
    """The side y = 0 of a mesh of tets"""
    with open(path) as g:
        rows = [q.split() for q in g]
    n, k = int(rows[0][0]), int(rows[0][1])
    P = [[float(v) for v in q[1:4]] for q in rows[1:n + 1]]
    for q in rows[n + 1:n + 1 + k]:
        T = [P[int(v) - 1] for v in q[3:]]
        T = [p for p in T if abs(p[1]) < 1e-9]
        if len(T) == 3:
            s.polygon([(x0 + f * p[0], y0 + f * (top - p[2])) for p in T],
                      fill=COLORS[int(q[1])], stroke=EDGE, width=0.25)


def layers(lagrit):
    """The first 2D example: the model, after condition, the cells"""
    deck = M.LAYERS.strip().split('\n')
    run(lagrit, deck + ['dump / avs / tet.inp / mo_tet',
                        'dump / avs / cond.inp / mo_cond'])
    X, m = V.read_seeds('layers_vor.inp')
    # the same without condition
    run(lagrit, [c.replace('/ mo_surf / mo_cond', '/ mo_surf / mo_tet')
                 for c in deck])
    X0, m0 = V.read_seeds('layers_vor.inp')
    s = Svg(760, 1290)
    f = 3.6
    n, n0 = (sum(u != 5 for u in q) for q in (m, m0))
    for k, title in enumerate((
            'The model: units 2 (yellow) and 3 (green) pinch out',
            'After condition: they end in walls',
            'The mesh: %d Voronoi cells' % n)):
        y0 = 30 + 325 * k
        s.text(20, y0 - 9, title, size=15, bold=True)
        if k < 2:
            front(s, ('tet.inp', 'cond.inp')[k], 20, y0, f, 80.0)
        else:
            draw(s, X, m, 5, (200., 80.), 20, y0, f)
    y0 = 1030
    for k, (Y, u, title) in enumerate((
            (X0, m0, 'Close up, without condition (%s cells)'
             % format(n0, ',')), (X, m, 'and with it (%d cells)' % n))):
        s.text(20 + 365 * k, y0 - 9, title, size=15, bold=True)
        window(s, Y, u, 5, (117., 8.), (35., 25.), 20 + 365 * k, y0, 10.0)
    s.save(os.path.join(HERE, 'conforming_voronoi_layers.svg'))


def tunnel(lagrit):
    """The second 2D example: the whole section, and the tunnel"""
    run(lagrit, M.TUNNEL.strip().split('\n'))
    X, m = V.read_seeds('tunnel_vor.inp')
    s = Svg(760, 915)
    s.text(20, 21, 'The section: %d Voronoi cells' % sum(u != 4 for u in m),
           size=15, bold=True)
    draw(s, X, m, 4, (100., 50.), 20, 30, 7.2)
    s.text(20, 421, 'Close up: the lining (green)', size=15, bold=True)
    window(s, X, m, 4, (21., 13.), (18., 12.), 20, 430, 40.0)
    s.save(os.path.join(HERE, 'conforming_voronoi_tunnel.svg'))


# ---- the 3D example

def read_cells(path):
    """The cells dump / control_volume / paraview wrote: points, material,
    and the faces of each cell."""
    with open(path, 'rb') as f:
        data = f.read()
    start = data.index(b'_', data.index(b'<AppendedData')) + 1
    head = data[:start].decode('latin-1')

    def array(name):
        """one array of the file"""
        line = [q for q in head.split('\n') if 'Name="%s"' % name in q][0]
        at = start + int(line.split('offset="')[1].split('"')[0])
        n = struct.unpack_from('<Q', data, at)[0] // 8
        kind = 'd' if 'Float64' in line else 'q'
        return struct.unpack_from('<%d%s' % (n, kind), data, at + 8)
    p = array('Points')
    P = [p[k:k + 3] for k in range(0, len(p), 3)]
    fc, fo = array('face_connectivity'), array('face_offsets')
    pf, po = array('polyhedron_to_faces'), array('polyhedron_offsets')
    F = [fc[a:b] for a, b in zip((0,) + fo, fo)]
    return P, array('material'), [[F[k] for k in pf[a:b]]
                                  for a, b in zip((0,) + po, po)]


def outside(P, m, faces, keep, behind):
    """The faces that only one of the cells to draw has: (material,
    corners, outward normal). To draw: the whole cells of the materials
    keep whose middle has y > behind (a crinkle clip)."""
    seen = {}
    for u, cell in zip(m, faces):
        if u not in keep:
            continue
        q = {k for c in cell for k in c}
        mid = [sum(P[k][a] for k in q) / len(q) for a in range(3)]
        if mid[1] < behind:
            continue
        for c in cell:
            key = tuple(sorted(tuple(round(v, 7) for v in P[k])
                               for k in set(c)))
            seen.setdefault(key, []).append((u, c, mid))
    for same in seen.values():
        if len(same) > 1 or len(set(same[0][1])) < 3:
            continue
        u, c, mid = same[0]
        n = [0.0] * 3
        for i, k in enumerate(c):
            a, b = P[c[i - 1]], P[k]
            for j in range(3):
                g, h = (j + 1) % 3, (j + 2) % 3
                n[j] += a[g] * b[h] - a[h] * b[g]
        size = math.sqrt(sum(v * v for v in n))
        if size < 1e-9:
            continue
        side = sum(v * (P[c[0]][j] - mid[j]) for j, v in enumerate(n))
        yield u, [P[k] for k in c], [v / math.copysign(size, side)
                                     for v in n]


def shade(color, light):
    """a color, darker"""
    return '#' + ''.join('%02x' % int(int(color[k:k + 2], 16) * light)
                         for k in (1, 3, 5))


def pinch(lagrit):
    """The cells of the pinch-out: all, cut open, without the upper unit."""
    run(lagrit, M.PINCH.strip().split('\n') + [
        'dump / control_volume / mo_vor / paraview, pin / exclude, 4'])
    P, m, faces = read_cells('pin_cells.vtu')
    turn, up = math.radians(-28), math.radians(24)
    ct, st, cu, su = math.cos(turn), math.sin(turn), math.cos(up), \
        math.sin(up)

    def view(p):
        """right, up, toward the eye"""
        x, y = ct * p[0] - st * p[1], st * p[0] + ct * p[1]
        return x, su * y + cu * p[2], -cu * y + su * p[2]
    s = Svg(760, 1325)
    for k, (keep, behind, title) in enumerate((
            ((1, 2, 3), -1., 'All %s cells' % format(len(m), ',')),
            ((1, 2, 3), 2., 'Cut open: only the cells with their middle '
             'behind y = 2 (a crinkle clip)'),
            ((1, 2), -1., 'Without unit 3: the top of units 1 and 2'))):
        todo = []
        for u, c, n in outside(P, m, faces, keep, behind):
            v = view(n)
            if v[2] <= 1e-6:
                continue
            q = [view(p) for p in c]
            light = 0.70 + 0.30 * max(0.0, 0.9 * n[2] - 0.3 * n[1] +
                                      0.1 * n[0])
            todo.append((sum(p[2] for p in q) / len(q), u, q, light))
        todo.sort(key=lambda t: t[0])
        lo = min(p[0] for t in todo for p in t[2])
        hi = max(p[1] for t in todo for p in t[2])
        y0 = 40 + 465 * k
        s.text(20, y0 - 18, title, size=15, bold=True)
        f = 78.0
        for _, u, q, light in todo:
            s.polygon([(20 + f * (p[0] - lo), y0 + f * (hi - p[1]))
                       for p in q], fill=shade(COLORS[u], light),
                      stroke=EDGE, width=0.35)
    s.save(os.path.join(HERE, 'conforming_voronoi_pinch.svg'))


def condition(lagrit):
    """The wedge of CONDITION.md, without and with condition."""
    deck = M.DECKS['cv17_pinch']
    run(lagrit, [c for c in deck if 'mo_v' not in c] + [
        c for c in deck if 'conforming' in c] + [
        'dump / avs / v0.inp / mo_v0', 'dump / avs / v1.inp / mo_v'])
    s = Svg(760, 626)
    f = 86.0
    for k, (name, title) in enumerate((
            ('v0', 'Without conditioning: %s Voronoi cells'),
            ('v1', 'After condition / thin_units: %s Voronoi cells'))):
        X, m = V.read_seeds(name + '.inp')
        y0 = 32 + 300 * k
        s.text(36, y0 - 9, title % format(sum(u != 4 for u in m), ','),
               size=14, bold=True)
        for u, P in V.section(X, m, 0.95, 4, 2.2):
            s.polygon([(36 + f * x, y0 + f * (3 - z)) for x, z in P],
                      fill=COLORS[u], stroke=EDGE, width=0.35)
    s.save(os.path.join(HERE, 'condition_voronoi.svg'))


def main(lagrit):
    """All of them."""
    lagrit = os.path.abspath(lagrit)
    with tempfile.TemporaryDirectory() as d:
        os.chdir(d)
        why(lagrit)
        disks()
        layers(lagrit)
        tunnel(lagrit)
        pinch(lagrit)
        condition(lagrit)
        os.chdir(HERE)


if __name__ == '__main__':
    main(sys.argv[1] if len(sys.argv) > 1 else
         os.path.join(ROOT, 'build', 'lagrit'))
