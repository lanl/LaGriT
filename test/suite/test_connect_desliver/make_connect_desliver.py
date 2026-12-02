#!/usr/bin/env python3
"""make_connect_desliver.py WORKDIR

Writes the point sets and decks of test_connect_desliver (Python 3,
standard library only) and WORKDIR/expect.json.

Each point set is connected with connect / exact (its default desliver
pass, tolerance 1e-10) and with connect / exact / desliver, 0 (the
exact Delaunay tetrahedralization, no flips); one set also with
desliver, 1e-8, and one with plain connect / desliver (not done: the
option is for connect / exact). Every deck writes its mesh (dump / avs)
and its control volumes (dump / control_volume ... stor), so the
checker can compare the two meshes and their .stor files.

  rnd     2000 random points: no near ties, no slivers; desliver must
          change nothing
  j12     a 7 x 7 x 7 unit lattice jittered by up to 1e-12: every cube a
          near tie
  oct     the cube centers and face centers of a 6 x 6 x 6 unit
          lattice (864 points) jittered by up to 1e-13: groups of more
          than four points nearly on one sphere; many 4-to-4 flips
  c2p     5183 seeds of the conforming Voronoi suite's C2_tilt_45
          (lagrit_cvor3d_suite_surf), three materials, in
          [4,6] x [4,6] x [4,6] (data/c2p.inp)
  c4p     1548 seeds of C4_sheet_1, three materials, in
          [7.5,10] x [0,2.5] x [-2.5,0] (data/c4p.inp)

Coordinates are written with 17 significant digits (the c2p and c4p
files hold the numbers LaGriT read), so the checker tests the meshes
against exactly the coordinates LaGriT used.
"""
import json
import os
import random
import shutil
import sys

ABOUT = {
    "rnd": "2000 random points in the unit cube: no near ties, so no slivers; "
           "desliver must leave the mesh as it is.",
    "j12": "A 7 x 7 x 7 unit lattice jittered by up to 1e-12: every cube is a near tie, and the exact "
           "Delaunay tetrahedralization holds slivers made of four points of a cube face.",
    "oct": "The cube centers and face centers of a 6 x 6 x 6 unit lattice (864 points), jittered by "
           "up to 1e-13: groups of more than four points nearly on one sphere, and many 4-to-4 flips.",
    "c2p": "5183 seeds of the conforming Voronoi case C2_tilt_45 (three materials, a crest at 45 "
           "degrees), in the box [4,6]^3: the mesh where the slivers were found.",
    "c4p": "1548 seeds of the conforming Voronoi case C4_sheet_1 (a thin sheet between two "
           "materials), in the box [7.5,10] x [0,2.5] x [-2.5,0].",
}


def lattice_jitter(n, amp, rng):
    return [(i + rng.uniform(-amp, amp), j + rng.uniform(-amp, amp), k + rng.uniform(-amp, amp))
            for i in range(n) for j in range(n) for k in range(n)]


def octa(n, amp, rng):
    pts = []
    for i in range(n):
        for j in range(n):
            for k in range(n):
                for p in ((i + .5, j + .5, k + .5), (i + .5, j + .5, k), (i + .5, j, k + .5), (i, j + .5, k + .5)):
                    pts.append(tuple(c + rng.uniform(-amp, amp) for c in p))
    return pts


def main(work):
    here = os.path.dirname(os.path.abspath(__file__))
    rng = random.Random(11)
    sets = {
        "rnd": [(rng.random(), rng.random(), rng.random()) for _ in range(2000)],
        "j12": lattice_jitter(7, 1e-12, rng),
        "oct": octa(6, 1e-13, rng),
        "c2p": None,
        "c4p": None,
    }
    exp = {}
    decks = []
    for i, (name, pts) in enumerate(sets.items()):
        src = "pts_%s.inp" % name
        if pts is None:
            shutil.copy(os.path.join(here, "data", name + ".inp"), os.path.join(work, src))
            with open(os.path.join(work, src)) as f:
                f.readline()
                n = int(f.readline().split()[0])
        else:
            n = len(pts)
            with open(os.path.join(work, src), "w") as f:
                f.write("%d 0 0 0 0\n" % n)
                for k, p in enumerate(pts):
                    f.write("%d %.17g %.17g %.17g\n" % (k + 1, *p))
        modes = [("on", " / exact"), ("off", " / exact / desliver, 0")]
        if name == "j12":
            modes.append(("t8", " / exact / desliver, 1e-8"))
        if name == "rnd":
            modes.append(("plain", " / desliver"))
        for mode, opt in modes:
            deck = "cd%02d_%s_%s" % (i + 1, name, mode)
            mats = pts is None
            with open(os.path.join(work, deck + ".lgi"), "w") as f:
                f.write("* test_connect_desliver %s\n" % deck)
                f.write("cmo / create / mo / / / tet\n")
                f.write("read / avs / %s / mo\n" % src)
                if not mats:
                    f.write("cmo / setatt / mo / imt / 1 0 0 / 1\n")
                f.write("cmo / setatt / mo / itp / 1 0 0 / 0\n")
                f.write("connect%s\n" % opt)
                f.write("dump / avs / out_%s.inp / mo / 1 1 0 0\n" % deck)
                if mode != "plain":
                    f.write("dump / control_volume / mo / stor, out_%s.stor\n" % deck)
                f.write("finish\n")
            exp[deck] = {"set": name, "mode": mode, "n": n, "mats": mats, "about": ABOUT[name],
                         "tol": {"on": 1e-10, "t8": 1e-8}.get(mode, 0.0)}
            decks.append(deck)
    json.dump(exp, open(os.path.join(work, "expect.json"), "w"), indent=1)
    print("wrote %d decks to %s" % (len(decks), work))


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
