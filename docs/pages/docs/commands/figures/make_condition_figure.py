"""make_condition_figure.py [WORK]: two figures of CONDITION.md. Python 3
standard library.

  condition_thin_units.svg   the example, case co16_manual of
                             test/suite/test_condition
  condition_pinch_out.svg    a layer that pinches out, case co17_pinch_out

First run that suite: it writes the meshes co16_*.inp and co17_*.inp in its
folder work (WORK, if that is another one). The decks are in
make_condition.py there.

Not made here: condition_voronoi.svg, the Voronoi cells of the same two
models. Its vertices came from the prototype (Python) of a command that
is not in LaGriT yet (Dec 2026).
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, *['..'] * 5, 'test', 'suite')
sys.path[:0] = [os.path.join(SUITE, x) for x in (
    'test_condition', 'cv_dual_tools')]
import condlib as C  # noqa: E402
from check_condition import section  # noqa: E402
from svgdraw import Svg  # noqa: E402

COLORS = {1: '#8ecae6', 2: '#ffd166', 3: '#a8dba8'}


def example(work):
    """The two meshes, each cut at y = 0.95."""
    s = Svg(760, 600)
    f = 86.0
    for n, (name, title) in enumerate((
            ('tet', 'mo_tet: unit 2 is 0.05 thick on the left, 0.85 on the '
             'right'),
            ('out', 'mo_out: cut where unit 2 is 1.6 x 0.265 thick; the thin '
             'part is unit 3 now'))):
        X, T, U, _ = C.read_avs(os.path.join(work, 'co16_%s.inp' % name))
        y0 = 30 + 295 * n
        s.text(36, y0 - 8, title, size=14, bold=True)
        for u, p in section(X, T, U, 0.95):
            s.polygon([(36 + f * x, y0 + f * (3 - z)) for x, z in p],
                      fill=COLORS[u], stroke='#7b8a94', width=0.4)
        for u, x, z in ((1, 7.6, 0.45), (2, 7.6, 1.3), (3, 7.6, 2.4)):
            s.text(36 + f * x, y0 + f * (3 - z), str(u), size=20, bold=True)
    s.save(os.path.join(HERE, 'condition_thin_units.svg'))


def pinch_out(work):
    """The layer that pinches out: stacked, stacked with a pinch distance,
    conditioned. Only the part from z = 0.55 to 2.05."""
    s = Svg(760, 545)
    f = 86.0
    low, high = 0.55, 2.05
    for n, (name, title) in enumerate((
            ('zero', 'As stacked: unit 2 goes from a finite thickness to '
             'zero. It opens at 1.2 degrees'),
            ('step', 'With pinch, 0.265: still to zero, now within one grid '
             'cell. It opens at 32 degrees'),
            ('out', 'With condition, t_min 0.265: unit 2 ends in a wall. No '
             'thin part, no edge'))):
        X, T, U, _ = C.read_avs(os.path.join(work, 'co17_%s.inp' % name))
        y0 = 30 + 175 * n
        s.text(36, y0 - 8, title, size=14, bold=True)
        for u, p in section(X, T, U, 0.95):
            p = clip(clip(p, low, 1), high, -1)
            if len(p) > 2:
                s.polygon([(36 + f * x, y0 + f * (high - z)) for x, z in p],
                          fill=COLORS[u], stroke='#7b8a94', width=0.4)
        for u, x, z in ((1, 7.6, 0.68), (2, 7.6, 1.25), (3, 7.6, 1.86)):
            s.text(36 + f * x, y0 + f * (high - z), str(u), size=20,
                   bold=True)
    s.save(os.path.join(HERE, 'condition_pinch_out.svg'))


def clip(p, z, side):
    """The part of a polygon above (side 1) or below (-1) the height z."""
    out = []
    for i, a in enumerate(p):
        b = p[(i + 1) % len(p)]
        da, db = side * (a[1] - z), side * (b[1] - z)
        if da >= 0:
            out.append(a)
        if da * db < 0:
            w = da / (da - db)
            out.append(tuple(a[k] + w * (b[k] - a[k]) for k in (0, 1)))
    return out


def main(work):
    """Both figures."""
    example(work)
    pinch_out(work)


if __name__ == '__main__':
    main(sys.argv[1] if len(sys.argv) > 1 else
         os.path.join(SUITE, 'test_condition', 'work'))
