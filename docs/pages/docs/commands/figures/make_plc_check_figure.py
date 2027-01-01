"""make_plc_check_figure.py: the example and the figure of compute /
plc_check in COMPUTE.md. Python 3 standard library.

  python3 -I make_plc_check_figure.py input DIR
      writes DIR/surface.inp, DIR/broken.inp and DIR/example.lgi, the
      examples of COMPUTE.md: run lagrit < example.lgi in DIR
  python3 -I make_plc_check_figure.py draw DIR
      writes plc_check_example.svg, plc_check_t_min.svg and
      plc_check_ball_size.svg here, and conforming_voronoi_floor.svg, from
      what the example wrote

surface.inp: blocks of three materials with a fault at x = 2 that lifts
the interface between materials 1 and 2 by 0.25, and a block of material
3. broken.inp: the same with one triangle of that interface missing and
the two materials of another swapped. folded.inp: a ball with a thin fold
in its surface. It uses the shapes and drawing
tools of test/suite (test_cv_check, test_plc_check, cv_dual_tools).
"""

import math
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, *['..'] * 5, 'test', 'suite')
sys.path[:0] = [os.path.join(SUITE, x) for x in (
    'test_cv_check', 'test_plc_check', 'test_conforming_voronoi',
    'test_cvor_rough', 'cv_dual_tools')]
import cvlib as C  # noqa: E402
import plclib as L  # noqa: E402
from check_cvor_rough import floor_picture  # noqa: E402
from check_plc_check import SIZES  # noqa: E402
from make_plc_check import fault  # noqa: E402
from svgdraw import Svg, Projector  # noqa: E402

DECK = """read / avs / surface.inp / mo_plc
compute / plc_check / mo_plc / lines, mo_lines / corners, mo_corners &
  / patch, id_patch
dump / avs / lines.inp / mo_lines
dump / avs / corners.inp / mo_corners
dump / avs / patches.inp / mo_plc
* the same surface with two mistakes
read / avs / broken.inp / mo_broken
compute / plc_check / mo_broken
* is anything thinner, closer or shorter than 0.3?
compute / plc_check / mo_plc / t_min, 0.3 / thin, mo_thin
dump / avs / thin.inp / mo_thin
* how small do the cells have to be?
read / avs / folded.inp / mo_ball
compute / plc_check / mo_ball / h_ceiling, 0.15 / ball_size, size
dump / avs / ball_size.inp / mo_ball
* the cells at the fold, without and with h_floor
createpts / conforming_voronoi / mo_vor / mo_ball / h_ceiling, 0.15 / &
  imt_id_ghost, 99
dump / avs / fine.inp / mo_vor
createpts / conforming_voronoi / mo_vor / mo_ball / h_ceiling, 0.15 / &
  h_floor, 0.03 / imt_id_ghost, 99
dump / avs / floor.inp / mo_vor
finish
"""
COLORS = ['#8ecae6', '#ffd166', '#a8dba8', '#f4a6a6', '#c8b6ff', '#ffb77a',
          '#9bd1c9', '#e8c7e0', '#d6d58e', '#b0bec5']


def broken():
    P, T, a, b = fault()
    k = [i for i in range(len(T)) if (a[i], b[i]) == (1, 2)]
    # one on the raised side, away from the fault
    n = next(i for i in k if min(P[v][0] for v in T[i]) >= 3 and
             min(P[v][1] for v in T[i]) >= 1)
    a[n], b[n] = b[n], a[n]
    for x in (T, a, b):
        del x[k[4]]
    return P, T, a, b


def write_input(d):
    C.write_surface(os.path.join(d, 'surface.inp'), *fault())
    C.write_surface(os.path.join(d, 'broken.inp'), *broken())
    C.write_surface(os.path.join(d, 'folded.inp'), *L.folded())
    with open(os.path.join(d, 'example.lgi'), 'w') as f:
        f.write(DECK)


def triangles(s, pr, P, T, color, opacity=0.55):
    """The triangles, the far ones first."""
    def far(t):
        c = [sum(P[v][k] for v in t) / 3 for k in range(3)]
        u, e = math.radians(35), math.radians(25)
        return (math.cos(e) * (math.sin(u) * c[0] + math.cos(u) * c[1]) -
                math.sin(e) * c[2])
    for i in sorted(range(len(T)), key=lambda i: -far(T[i])):
        s.polygon([pr(P[v]) for v in T[i]], fill=color(i), stroke='#8899a6',
                  width=0.3, opacity=opacity)


def draw(d):
    s = Svg(1000, 400)
    # what is found: LaGriT's own patches, lines and corners
    P, T, _, A = C.read_avs(os.path.join(d, 'patches.inp'))
    pr = Projector(P, 20, 44, 460, 320)
    s.text(16, 24, 'Patches (colors), feature lines, corners (dots)',
           size=15, bold=True)
    triangles(s, pr, P, T,
              lambda i: COLORS[int(A['id_patch'][i]) % len(COLORS)])
    Q, S, _, X = C.read_avs(os.path.join(d, 'lines.inp'))
    for (i, j), n in zip(S, X['nfacets']):
        s.line(*pr(Q[i]), *pr(Q[j]), color='#111' if n < 3 else '#1f5fbf',
               width=1.4 if n < 3 else 2.8)
    for p in C.read_avs(os.path.join(d, 'corners.inp'))[0]:
        s.circle(*pr(p), 3.6, fill='#fff', stroke='#111', width=1.3)
    s.text(16, 388, 'blue: three or more triangles meet there', size=12,
           color='#1f5fbf')
    # the broken surface: only the interface, so that the mistakes show
    P, T, a, b = broken()
    x = L.analyze(P, T, a, b)
    pr = Projector(P, 520, 44, 460, 320)
    s.text(516, 24, 'Two mistakes in the interface (red)', size=15,
           bold=True)
    k = [i for i in range(len(T)) if {a[i], b[i]} == {1, 2}]
    triangles(s, pr, P, [T[i] for i in k], lambda i: '#cdd9e5', 0.8)
    out = L.analyze(P, [t for i, t in enumerate(T) if 0 in (a[i], b[i])])
    for u, v in out['feat']:
        s.line(*pr(P[u]), *pr(P[v]), color='#777', width=1.0)
    for u, v in [*x['open'], *x['disagree']]:
        s.line(*pr(P[u]), *pr(P[v]), color='#e00000', width=3.2)
    for e, t in ((x['open'], 'a triangle is missing'),
                 (x['disagree'], 'two materials swapped')):
        c = [sum(P[v][k] for i in e for v in i) / (2 * len(e))
             for k in range(3)]
        px, py = pr(c)
        s.line(px, py + 8, px, 372, color='#a00000', width=1.0)
        s.text(px, 388, t, size=13, color='#a00000', anchor='middle')
    s.save(os.path.join(HERE, 'plc_check_example.svg'))

    # t_min: the points of mo_thin on the interface and the block
    s = Svg(560, 420)
    P, T, a, b = fault()
    pr = Projector(P, 40, 44, 480, 330)
    s.text(16, 24, 'Closer than t_min = 0.3 (red)', size=15, bold=True)
    out = L.analyze(P, [t for i, t in enumerate(T) if 0 in (a[i], b[i])])
    k = [i for i in range(len(T)) if 0 not in (a[i], b[i])]
    triangles(s, pr, P, [T[i] for i in k],
              lambda i: '#ffd166' if 3 in (a[k[i]], b[k[i]]) else '#cdd9e5')
    for u, v in out['feat']:
        s.line(*pr(P[u]), *pr(P[v]), color='#777', width=1.0)
    Q, _, X, _ = C.read_avs(os.path.join(d, 'thin.inp'))
    for p, i in zip(Q, X['id_place']):
        if i:
            s.circle(*pr(p), 1.1, fill='#d00000', stroke='none', width=0)
        else:
            s.circle(*pr(p), 4.5, fill='#fff', stroke='#d00000', width=2)
    s.text(16, 408, 'dots: too close; circles: feature lines that are too '
           'short', size=12, color='#a00000')
    s.save(os.path.join(HERE, 'plc_check_t_min.svg'))

    # ball_size: LaGriT's own sizes, as parts of h_ceiling
    s = Svg(1000, 430)
    P, T, _, A = C.read_avs(os.path.join(d, 'ball_size.inp'))
    h = 0.15

    def color(i):
        return next(c for a, c, _ in SIZES if A['size'][i] >= a * h)
    s.text(16, 24, 'The smallest ball on each triangle', size=15, bold=True)
    triangles(s, Projector(P, 20, 40, 380, 350), P, T, color, 1.0)
    # the fold from near: the triangles around it
    at = [sum(P[v][k] for v in T[-1]) / 3 for k in range(3)]
    near = [i for i, t in enumerate(T) if all(
        C.dot(q, q) < 0.35 ** 2 for q in (C.sub(P[v], at) for v in t))]
    used = {v for i in near for v in T[i]}
    s.text(440, 24, 'The fold', size=15, bold=True)
    triangles(s, Projector([P[v] for v in used], 440, 50, 350, 320), P,
              [T[i] for i in near], lambda i: color(near[i]), 1.0)
    s.text(830, 70, 'h_ceiling down', size=13)
    for k, (_, c, t) in enumerate(SIZES):
        y = 90 + 26 * k
        s.polygon([(830, y), (852, y), (852, y + 16), (830, y + 16)], fill=c,
                  stroke='#555', width=0.5)
        s.text(860, y + 13, t, size=13)
    s.save(os.path.join(HERE, 'plc_check_ball_size.svg'))

    # h_floor, as test_cvor_rough draws it
    S = C.read_avs(os.path.join(d, 'folded.inp'))
    S = S[0], S[1], [0] * len(S[1]), [1] * len(S[1])
    both = []
    for n in ('fine', 'floor'):
        X, _, A, _ = C.read_avs(os.path.join(d, n + '.inp'))
        both.append((n, S, X, [int(m) for m in A['imt1']], h))
    floor_picture(os.path.join(HERE, 'conforming_voronoi_floor.svg'), *both)


if __name__ == '__main__':
    if len(sys.argv) != 3 or sys.argv[1] not in ('input', 'draw'):
        sys.exit(__doc__)
    (write_input if sys.argv[1] == 'input' else draw)(sys.argv[2])
