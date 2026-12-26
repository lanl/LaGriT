"""make_cv_check_figure.py: the example and the figures of compute /
cv_check in COMPUTE.md. Python 3 standard library.

  python3 -I make_cv_check_figure.py input DIR
      writes DIR/seeds.inp, DIR/surface.inp and DIR/example.lgi, the
      example of COMPUTE.md: run lagrit < example.lgi in DIR
  python3 -I make_cv_check_figure.py draw DIR
      writes cv_check_measure.svg (what is measured, a drawing) and
      cv_check_example.svg (DIR/bad.inp over the surface) here

The example: blocks with a fault at x = 2 that lifts the interface
between materials 1 and 2 from z = 1 to z = 1.25, seeds at the centers
of a 0.25 lattice (so the control volumes follow the blocks exactly), a
layer of ghosts around them (material 4), and the seeds within 0.5 of
the fault's lower line moved by up to 0.04, which bends their faces.
It uses the shapes and drawing tools of test/suite (test_cv_check,
cv_dual_tools).
"""

import os
import random
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, *['..'] * 5, 'test', 'suite')
sys.path[:0] = [os.path.join(SUITE, 'test_cv_check'),
                os.path.join(SUITE, 'cv_dual_tools')]
import cvlib as C  # noqa: E402
from svgdraw import Svg, ramp, Projector  # noqa: E402

DECK = """* the seeds connected as one material, then their own back
read / avs / seeds.inp / mo_mesh
cmo / addatt / mo_mesh / imt_seed / VINT / scalar / nnodes
cmo / copyatt / mo_mesh mo_mesh / imt_seed imt1
cmo / setatt / mo_mesh / imt / 1 0 0 / 1
cmo / setatt / mo_mesh / itp / 1 0 0 / 0
connect / exact
cmo / copyatt / mo_mesh mo_mesh / imt1 imt_seed
* the check, material 4 being the ghosts
read / avs / surface.inp / mo_plc
compute / cv_check / mo_mesh / mo_plc / exclude, 4 / bad_faces, mo_bad
dump / avs / bad.inp / mo_bad
finish
"""


def mat(x, y, z):
    return 1 if z < (1 if x < 2 else 1.25) else 2


def write_input(d):
    h = 0.25
    rnd = random.Random(3)
    P, m = [], []
    for k in range(-1, 9):
        for j in range(-1, 9):
            for i in range(-1, 17):
                p = [h * (i + .5), h * (j + .5), h * (k + .5)]
                ghost = (i in (-1, 16) or j in (-1, 8) or k in (-1, 8))
                m.append(4 if ghost else mat(*p))
                if (not ghost and
                        (p[0] - 2) ** 2 + (p[2] - 1) ** 2 < 0.25 and
                        1 <= j <= 6):
                    p = [c + rnd.uniform(-.04, .04) for c in p]
                P.append(tuple(p))
    C.write_points(os.path.join(d, 'seeds.inp'), P, m)
    e = [h * i for i in range(17)]
    C.write_surface(os.path.join(d, 'surface.inp'),
                    *C.voxel_surface(e, e[:9], e[:9], mat))
    with open(os.path.join(d, 'example.lgi'), 'w') as f:
        f.write(DECK)


def arrow(s, x1, y1, x2, y2, color):
    """A line with a small head at both ends."""
    s.line(x1, y1, x2, y2, color=color, width=1.6)
    L = ((x2 - x1) ** 2 + (y2 - y1) ** 2) ** 0.5
    u, v = (x2 - x1) / L, (y2 - y1) / L
    for x, y, g in ((x1, y1, 1), (x2, y2, -1)):
        s.polygon([(x, y), (x + g * 7 * u - 3 * v, y + g * 7 * v + 3 * u),
                   (x + g * 7 * u + 3 * v, y + g * 7 * v - 3 * u)],
                  fill=color)


def draw_measure(path):
    """A cut through a layer: the surface, one cell above and one below
    it, their face, and the three lengths."""
    s = Svg(640, 330)
    # the layer between the two surfaces, and its largest ball
    s.rect(20, 70, 600, 180, fill='#f3ead2')
    s.circle(480, 160, 90, fill='#fffaf0', stroke='#b08c3a', width=1.4)
    for y in (70, 250):
        s.line(20, y, 620, y, color='#222', width=2.4)
    s.text(26, 62, 'input surface (mo_plc)', size=13, bold=True)
    s.text(26, 270, 'input surface', size=13, bold=True)
    # two cells whose common face is tilted off the lower surface
    up = [(120, 250), (240, 224), (252, 140), (170, 122), (108, 160)]
    dn = [(120, 250), (240, 224), (250, 300), (180, 318), (114, 306)]
    s.polygon(up, fill='#a9cce8', stroke='#457', width=1, opacity=0.75)
    s.polygon(dn, fill='#c9dcc0', stroke='#575', width=1, opacity=0.75)
    s.line(120, 250, 240, 224, color='#c00', width=3)
    s.text(136, 176, 'control volume', size=12)
    s.text(136, 191, 'of material 2', size=12)
    s.text(130, 294, 'of material 1', size=12)
    arrow(s, 262, 224, 262, 250, '#c00')
    s.text(272, 233, 'distance of the face:', size=12, color='#a00')
    s.text(272, 247, 'its farthest corner', size=12, color='#a00')
    arrow(s, 480, 160, 480, 250, '#8a6a1c')
    for k, t in enumerate(('local', 'feature size', '(here half',
                           "the layer's", 'thickness)')):
        s.text(488, 172 + 14 * k, t, size=12, color='#6d5210')
    s.text(20, 24, 'What cv_check measures at each face between two '
           'materials (red)', size=15, bold=True)
    s.save(path)


def draw_example(path, d):
    """The surface's feature lines, the interface, and mo_bad."""
    P, T, _, A = C.read_avs(os.path.join(d, 'surface.inp'))
    c0 = [int(x) for x in A['itetclr0']]
    c1 = [int(x) for x in A['itetclr1']]
    lines = C.feature_size(P, T, c0, c1, [float('inf')] * len(P))[1]
    Q, _, B, _ = C.read_avs(os.path.join(d, 'bad.inp'))
    s = Svg(640, 430)
    pr = Projector(P, 30, 40, 580, 310)
    for t, a in zip(T, c0):
        if a > 0:                    # between materials 1 and 2
            s.polygon([pr(P[k]) for k in t], fill='#cdd9e5',
                      stroke='#8fa3b5', width=0.5, opacity=0.6)
    for a, b in lines:
        s.line(*pr(P[a]), *pr(P[b]), color='#222', width=1.2)
    top = 0.25
    for p, v in sorted(zip(Q, B['rel_feature']), key=lambda z: z[1]):
        s.circle(*pr(p), 3.4, fill=ramp((v - .05) / (top - .05)),
                 stroke='#333', width=0.4)
    s.text(20, 24, 'mo_bad: the %d faces beyond 5%% of the local feature '
           'size' % len(Q), size=15, bold=True)
    s.legend(40, 390, 220, 10, '0.05', '%g and more' % top, 'rel_feature')
    s.save(path)


if __name__ == '__main__':
    if len(sys.argv) != 3 or sys.argv[1] not in ('input', 'draw'):
        sys.exit(__doc__)
    if sys.argv[1] == 'input':
        write_input(sys.argv[2])
    else:
        draw_measure(os.path.join(HERE, 'cv_check_measure.svg'))
        draw_example(os.path.join(HERE, 'cv_check_example.svg'), sys.argv[2])
