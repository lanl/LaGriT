#!/usr/bin/env python3
"""make_connect_options.py WORKDIR

Writes the decks of test_connect_options (Python 3, standard library
only) and WORKDIR/expect.json, what each deck must produce. Each deck
runs one form of the connect command on one of four small meshes and
ends with  cmo / status / brief  (the checker reads the node and
element counts there) and  finish.

  A  3D, two materials split by a tilted plane (surface / intrface),
     6 x 6 x 6 points: the interface pass adds points unless noadd
  B  3D, 5 x 5 x 5 points, a subset chosen by a point range or a pset
  C  2D (triplane), two materials split by a tilted plane, 7 x 7
     points: the interface pass adds points unless noadd
  D  3D, 5 x 5 x 5 points, two materials given by imt alone (no
     geometry): x < 0.5 has imt 40 (or 2, the control), the rest 1;
     the last vertex has imt 1
  E  3D, 4 x 4 x 4 points in a mesh object for tets or for hexes: connect
     works only in one for tets (triangles in 2D: F, 4 x 4 points)
  G  3D, 40 x 40 x 40 points: how many lines connect writes

Counts are compared with other decks of the same mesh (same as, more
than), not with fixed numbers, so the suite does not depend on how
connect breaks ties.
"""
import json
import os
import sys

SETUP = {
"A": """cmo / create / mo
surface / s1 / reflect / box / 0. 0. 0. / 1. 1. 1.
surface / p / intrface / plane / 0. 0. .55 / 1. 0. .55 / 1. 1. .45
region / r1 / le s1 and le p
region / r2 / le s1 and gt p
mregion / m1 / le s1 and lt p
mregion / m2 / le s1 and gt p
createpts / xyz / 6 6 6 / 0. 0. 0. / 1. 1. 1. / 1 1 1
setpts
""",
"B": """cmo / create / mo
createpts / xyz / 5 5 5 / 0. 0. 0. / 1. 1. 1. / 1 1 1
cmo / setatt / mo / imt / 1 0 0 / 1
cmo / setatt / mo / itp / 1 0 0 / 0
pset / p1 / seq / 1 60 1
""",
"C": """cmo / create / mo / / / triplane
surface / s1 / reflect / box / -.1 -.1 -1. / 1.1 1.1 1.
surface / p / intrface / plane / .45 0. 0. / .55 1. 0. / .55 1. 1.
region / r1 / le s1 and le p
region / r2 / le s1 and gt p
mregion / m1 / le s1 and lt p
mregion / m2 / le s1 and gt p
createpts / xyz / 7 7 1 / 0. 0. 0. / 1. 1. 0. / 1 1 1
setpts
""",
"D": """cmo / create / mo
createpts / xyz / 5 5 5 / 0. 0. 0. / 1. 1. 1. / 1 1 1
cmo / setatt / mo / imt / 1 0 0 / 1
pset / p_lo / attribute / xic / 1 0 0 / lt 0.5
cmo / setatt / mo / itp / 1 0 0 / 0
""",
"E": "",
"F": """cmo / create / mo / / / quad
cmo / setatt / mo / ndimensions_geom / 1 0 0 / 2
createpts / xyz / 4 4 1 / 0. 0. 0. / 1. 1. 0. / 1 1 1
cmo / setatt / mo / imt / 1 0 0 / 1
""",
"G": """cmo / create / mo
createpts / xyz / 40 40 40 / 0. 0. 0. / 1. 1. 1. / 1 1 1
cmo / setatt / mo / imt / 1 0 0 / 1
""",
}
# mesh E: 64 vertices in mesh object %s of type %s; bricks: with 27 hexes
LATTICE = """cmo / create / %s / / / %s
createpts / xyz / 4 4 4 / 0. 0. 0. / 1. 1. 1. / 1 1 1
cmo / setatt / %s / imt / 1 0 0 / 3
"""
BRICKS = LATTICE.replace("createpts / xyz", "createpts / brick / xyz")
NOT_TET = "ERROR connect: %s is not a mesh object for tets"
BIG3 = "-10. -10. -10. / 10. -10. -10. / 0. 10. -10. / 0. 0. 10."
BIG2 = "-5. -5. 0. / 5. -5. 0. / 0. 5. 0."
DEP = "WARNING: connect: the coordinates of the enclosing"
IGN = "tokens after the point range ignored"

# deck: (setup, connect command, expectations, what it tests, V3.3.3)
# expectations: nodes / elements: ("eq", n) | ("gt", n) | ("same", deck)
#   has: texts in the output; hasnot: texts that must not be there;
#   atmost: (text, n), the text on n lines at most
DECKS = {
"oa01_connect": ("A", "connect", {"nodes": ("gt", 216)},
    "Plain connect: the interface pass adds points where edges cross the tilted plane.",
    "points added (334 nodes)"),
"oa02_noadd": ("A", "connect / noadd", {"nodes": ("eq", 216)},
    "noadd as token 2: no points added.", "same"),
"oa03_delaunay_noadd": ("A", "connect / delaunay / noadd",
    {"nodes": ("eq", 216), "elements": ("same", "oa02_noadd")},
    "noadd after delaunay: the same mesh as oa02.", "same"),
"oa04_range_noadd": ("A", "connect / delaunay / 1 0 0 / noadd",
    {"nodes": ("eq", 216), "elements": ("same", "oa02_noadd")},
    "A point range followed by noadd. V3.3.3 read 12 coordinates of an enclosing tet from the tokens after the range "
    "(noadd and whatever lay past the end of the command) and made no tets.",
    "0 elements"),
"oa05_noadd_first": ("A", "connect / noadd / old_order",
    {"nodes": ("eq", 216)},
    "noadd not the last token. V3.3.3 looked for noadd only in the last token, so it was ignored and points were added.",
    "noadd ignored (334 nodes)"),
"oa06_check_noadd": ("A", "connect / check_interface / noadd",
    {"nodes": ("eq", 216)},
    "check_interface and noadd together; V3.3.3 could take only one of them (the last token).",
    "check_interface ignored"),
"oa07_check": ("A", "connect / check_interface",
    {"nodes": ("gt", 216)},
    "check_interface alone: the interface pass runs, with the extra check of interface-to-interface edges.",
    "same"),
"oa08_bigtet": ("A", "connect / delaunay / 1 0 0 / %s / noadd" % BIG3,
    {"nodes": ("eq", 216), "elements": ("gt", 0), "has": [DEP]},
    "The coordinates of the enclosing tetrahedron given: used, with a WARNING that they are deprecated.",
    "used, no warning"),
"oa09_partial": ("A", "connect / delaunay / 1 0 0 / -10. -10. -10.",
    {"nodes": ("same", "oa01_connect"), "elements": ("same", "oa01_connect"), "has": [IGN]},
    "Three numbers after the point range, not the 12 an enclosing tetrahedron needs: a WARNING, ignored. "
    "V3.3.3 read 12 numbers, 9 of them past the end of the command.",
    "garbage coordinates"),
"ob01_range": ("B", "connect / delaunay / 1 60 1", {"nodes": ("eq", 125), "elements": ("gt", 0)},
    "Points 1 to 60 only.", "same"),
"ob02_range_nodelaunay": ("B", "connect / 1 60 1",
    {"elements": ("same", "ob01_range")},
    "The point range without delaunay in token 2. V3.3.3 took 1 as the algorithm name and read the range from "
    "60 1, and made no tets.", "0 elements"),
"ob03_pset": ("B", "connect / pset get p1",
    {"elements": ("same", "ob01_range")},
    "A pset without delaunay in token 2 (an example in CONNECT1.md). V3.3.3 read pset as the algorithm name and "
    "connected every point.", "all 125 points"),
"ob04_delaunay_pset": ("B", "connect / delaunay / pset get p1",
    {"elements": ("same", "ob01_range")},
    "The same pset after delaunay.", "same"),
"ob05_all": ("B", "connect / delaunay / 1 0 0", {"nodes": ("eq", 125), "elements": ("gt", 0)},
    "1 0 0: every point.", "same"),
"oc01_connect": ("C", "connect", {"nodes": ("gt", 49)},
    "2D: the interface pass adds points where edges cross the plane.", "same (61 nodes)"),
"oc02_noadd": ("C", "connect / noadd", {"nodes": ("eq", 49)},
    "2D noadd. V3.3.3 recognised noadd in 2D only as token 18 and ignored it here.",
    "noadd ignored (61 nodes)"),
"oc03_range_noadd": ("C", "connect / delaunay / 1 0 0 / noadd",
    {"nodes": ("eq", 49), "elements": ("same", "oc02_noadd")},
    "2D: a point range and noadd.", "noadd ignored"),
"oc04_bigtri": ("C", "connect / delaunay / 1 0 0 / %s / noadd" % BIG2,
    {"nodes": ("eq", 49), "elements": ("same", "oc02_noadd"), "has": [DEP]},
    "2D: the 9 coordinates of the enclosing triangle: used, with the deprecation WARNING.",
    "noadd ignored, no warning"),
"oc05_check": ("C", "connect / check_interface",
    {"nodes": ("same", "oc01_connect"), "has": ["WARNING: connect: check_interface is for 3D connect"]},
    "2D: check_interface exists only in 3D: a WARNING, then a plain connect.", "ignored silently"),
"oc06_old_order_noadd": ("C", "connect / old_order / noadd", {"nodes": ("eq", 49)},
    "2D: old_order and noadd together.", "-"),
"od01_imt2": ("D", "cmo / setatt / mo / imt / pset get p_lo / 2\nconnect",
    {"nodes": ("eq", 125), "elements": ("gt", 0)},
    "Two materials, imt 1 and 2, set by imt alone (no geometry): the control for od02.",
    "same"),
"od02_imt40": ("D", "cmo / setatt / mo / imt / pset get p_lo / 40\nconnect",
    {"nodes": ("eq", 125), "elements": ("same", "od01_imt2")},
    "The same with imt 40 in place of 2. connect keeps a bit per material in blocks of 32, but sized them from a "
    "count of the materials that started from an unset value, so imt 40 (block 2) was written past the list.",
    "MMVERIFY: matlst overwritten, no mesh"),
"oe01_tet": ("E", LATTICE % ("mo", "tet", "mo") + "connect\nresetpts / itp",
    {"nodes": ("eq", 64), "elements": ("gt", 0), "hasnot": ["ERROR"]},
    "A mesh object for tets: the control for the next decks.", "-"),
"oe02_again": ("E", LATTICE % ("mo", "tet", "mo") + "connect\nresetpts / itp\nconnect\nresetpts / itp",
    {"nodes": ("eq", 64), "elements": ("same", "oe01_tet"), "hasnot": ["ERROR"]},
    "connect in a mesh object that has tets already: they are replaced, the mesh is the same.", "same"),
"oe03_hex_cells": ("E", BRICKS % ("mo", "hex", "mo") + "connect\nresetpts / itp",
    {"nodes": ("eq", 64), "elements": ("eq", 27), "has": [NOT_TET % "mo"]},
    "A mesh object for hexes, with 27 hexes: an ERROR, and the hexes are still there.",
    "a crash"),
"oe04_hex_empty": ("E", LATTICE % ("mo", "hex", "mo") + "connect\nresetpts / itp",
    {"nodes": ("eq", 64), "elements": ("eq", 0), "has": [NOT_TET % "mo"]},
    "A mesh object for hexes, vertices only: an ERROR.", "tets written, then a crash in resetpts"),
"oe05_what_the_error_says": ("E", BRICKS % ("mo_hex", "hex", "mo_hex") + "connect\n"
    "cmo / create / mo / / / tet\ncopypts / mo / mo_hex\ncmo / select / mo\nconnect\nresetpts / itp",
    {"nodes": ("eq", 64), "elements": ("same", "oe01_tet"), "has": [NOT_TET % "mo_hex"]},
    "The ERROR, then what it says to do: the vertices copied to a mesh object for tets, and connect there.",
    "no ERROR; the tets in mo are right"),
"of01_quad": ("F", "connect", {"nodes": ("eq", 16), "elements": ("eq", 0),
    "has": ["ERROR connect: mo is not a mesh object for triangles"]},
    "2D: a mesh object for quads: an ERROR.", "triangles with wrong neighbors"),
"og01_lines": ("G", "connect", {"nodes": ("eq", 64000), "elements": ("gt", 0),
    "hasnot": ["ntets="], "atmost": ("% done", 20)},
    "Progress lines: at most 20 for a mesh, and none within 3 seconds.", "12 lines"),
}


def main(work):
    os.makedirs(work, exist_ok=True)
    exp = {}
    for deck, (s, cmd, e, about, old) in DECKS.items():
        with open(os.path.join(work, deck + ".lgi"), "w") as f:
            f.write("* test_connect_options %s\n" % deck)
            f.write(SETUP[s])
            f.write(cmd + "\n")
            if s != "G":
                f.write("dump / avs / out_%s.inp / mo / 1 1 1 0\n" % deck)
            f.write("cmo / status / mo / brief\nfinish\n")
        exp[deck] = dict(e, setup=s, cmd=cmd, about=about, old=old)
    json.dump(exp, open(os.path.join(work, "expect.json"), "w"), indent=1)
    print("wrote %d decks to %s" % (len(DECKS), work))


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
