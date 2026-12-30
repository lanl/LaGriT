#!/usr/bin/env python3
"""make_stack_figure.py

Draws stack_options.svg of the manual page STACK from stacks that LaGriT
made: run test/suite/test_stack/run_stack_tests.sh first, the AVS files
are in its folder work. Python 3, standard library only.
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, "../../../../../test/suite/test_stack")
sys.dont_write_bytecode = True
sys.path.insert(0, SUITE)
from check_stack import Mesh, section  # noqa: E402

o = []
for i, (f, title, note) in enumerate((
        ("sk05_a", "four surfaces", "a lower layer truncates the upper"),
        ("sk01_c", "s2.inp 2 3 ... s4.inp 4 2", "3 and 2 refinement layers"),
        ("sk03_b", "buffer 3.", "below and above each interface"),
        ("sk04_a", "trunc", "the top surface truncates all"),
        ("sk05_c", "pinch 9.", "thinner than 9: put on the layer below"),
        ("sk06_a", "dpinch 3. / dmin 6.", "no unit is between 0 and 6 thick"))):
    S = Mesh(os.path.join(SUITE, "work", f + ".inp"))
    S.type = [int(v) for v in S.A["layertyp"]]
    S.n = 25
    S.layers = len(S.V) // S.n
    x, y = 330 * (i % 3), 270 * (i // 3)
    s = section(title, S, 315, 230).replace("<svg ", '<svg x="%d" y="%d" ' % (x, y), 1).replace('font-size="11"', 'font-size="14"')
    o.append(s + '<text x="%d" y="%d" fill="#444">%s</text>' % (x + 12, y + 246, note))
with open(os.path.join(HERE, "stack_options.svg"), "w") as f:
    f.write('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 980 530" width="980" height="530" font-family="Helvetica,Arial,sans-serif" font-size="13">'
            '<rect width="100%%" height="100%%" fill="#fff"/>%s</svg>\n' % "".join(o))
