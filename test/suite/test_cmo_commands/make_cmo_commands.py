#!/usr/bin/env python3
"""make_cmo_commands.py WORKDIR

Writes the decks of test_cmo_commands (Python 3, standard library only)
and WORKDIR/expect.json, what each deck must produce: texts that must
appear ("has"), texts that must not ("lacks"), and texts counted
("count"), all in LaGriT's output.

Every deck ends with  finish.

  cc01_delatt_all   cmo / delatt / mo / -all- deletes the temporary
                    attributes (two added with cmo / addatt, which
                    makes temporary ones by default) and keeps a
                    permanent one; cmo / DELATT / mo / -all- then
                    deletes the permanent one too and keeps the
                    standard attributes (GitHub #163, #108: both were
                    "Attribute does not exist: -all-")
  cc02_status_gone  cmo / status of a deleted mesh object names that
                    mesh object (GitHub #159: it named the current one)
  cc03_math_imt     math with imt (not imt1) as its source: the values
                    of imt1 (GitHub #31: a segmentation fault); an
                    unknown attribute: an ERROR, LaGriT goes on
  cc04_setatt_word  cmo / setatt with an undefined name for the value:
                    an ERROR, the attribute unchanged (GitHub #55: set
                    to garbage, 6.95e-310); a defined name is used
  cc05_no_mesh      commands that work on the current mesh object, with
                    none: an ERROR for each (they crashed, or stopped
                    LaGriT). The last ones: after cmo / delete
  cc06_no_vertices  the same with a mesh object without vertices
  cc07_quad_count   quadxy, quadxyz with a count of 0 (2.5 is read as
                    0): an ERROR; it damaged memory
  cc08_no_cells     extract from a mesh object without cells: an ERROR
                    (it crashed), and no output mesh object
  cc09_small_number cmo / printatt of 1e-150 and -1e200: with the E
"""
import json
import os
import sys


def write(work, name, lines):
    with open(os.path.join(work, name), "w", newline="\n") as f:
        f.write("\n".join(lines) + "\n")


PTS = "createpts / xyz / 2,2,2 / 0. 0. 0. / 1. 1. 1. / 1,1,1"
ROW = " %s VDOU"                         # an attribute row in cmo / status


def main(work):
    E = {}

    write(work, "cc01_delatt_all.lgi", [
        "cmo / create / mo / / / tet", PTS,
        "cmo / addatt / mo / t_one / vdouble / scalar / nnodes",
        "cmo / addatt / mo / t_two / vdouble / scalar / nnodes",
        "cmo / addatt / mo / p_one / vdouble / scalar / nnodes / linear / permanent",
        "cmo / delatt / mo / -all-",
        "cmo / status / mo",
        "cmo / DELATT / mo / -all-",
        "cmo / status / mo",
        "cmo / printatt / mo / imt1 / minmax",
        "finish"])
    E["cc01_delatt_all"] = {
        "has": ["delatt -all- mo: deleted 2 temporary attributes",
                "DELATT -all- mo: deleted 1 attributes",
                " imt1                             0                0"],
        "lacks": ["does not exist: -all-", "Segmentation fault"],
        "count": {ROW % "t_one": 0, ROW % "t_two": 0, ROW % "p_one": 1}}

    write(work, "cc02_status_gone.lgi", [
        "cmo / create / mo1 / / / tet",
        "cmo / create / mo2 / / / tet",
        "cmo / delete / mo1",
        "cmo / status / mo1",
        "finish"])
    E["cc02_status_gone"] = {
        "has": ["Mesh Object does not exist: mo1"],
        "lacks": ["does not exist: mo2"], "count": {}}

    write(work, "cc03_math_imt.lgi", [
        "cmo / create / mo / / / tet", PTS,
        "cmo / setatt / mo / imt / 2",
        "cmo / addatt / mo / b / vint / scalar / nnodes",
        "math / add / mo / b / 1,0,0 / mo / imt / 3",
        "cmo / printatt / mo / b / minmax",
        "math / add / mo / b / 1,0,0 / mo / no_such_att / 3",
        "cmo / printatt / mo / b / minmax",
        "finish"])
    E["cc03_math_imt"] = {
        "has": ["ERROR math: no attribute no_such_att in mo"],
        "lacks": ["Segmentation fault"],
        "count": {" b                                5                5": 2}}

    write(work, "cc04_setatt_word.lgi", [
        "cmo / create / mo / / / tet", PTS,
        "cmo / addatt / mo / a / vdouble / scalar / nnodes",
        "cmo / setatt / mo / a / 1,0,0 / UNDEFINED_NAME",
        "cmo / printatt / mo / a / minmax",
        "define / VAL / 2.5",
        "cmo / setatt / mo / a / 1,0,0 / VAL",
        "cmo / printatt / mo / a / minmax",
        "finish"])
    E["cc04_setatt_word"] = {
        "has": ["ERROR cmo/setatt: the value UNDEFINED_NAME is not a number, for a",
                " a                  0.000000000E+00  0.000000000E+00",
                " a                  2.500000000E+00  2.500000000E+00"],
        "lacks": ["-310"], "count": {}}

    # every command that crashed, was silent or only said "error in
    # command" when there was no mesh object
    CUR = [("surface", " / s1 / reflect / box / 0. 0. 0. / 1. 1. 1."),
           ("region", " / r1 / le s1"), ("mregion", " / m1 / le s1"),
           ("offsetsurf", " / s2 / s1 / 0.1"),
           ("pset", " / p1 / attribute / imt / 1 0 0 / eq / 1"),
           ("eltset", " / e1 / itetclr / eq / 1"),
           ("setpts", ""), ("settets", ""),
           ("quadxy", " / 3 3 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0."),
           ("quadxyz", " / 3 3 3 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0."
                       " / 0. 0. 1. / 1. 0. 1. / 1. 1. 1. / 0. 1. 1."),
           ("rz", " / xyz / 3 3 3 / 0. 0. 0. / 1. 1. 1. / 1 1 1"),
           ("rzbrick", " / xyz / 3 3 3 / 0. 0. 0. / 1. 1. 1. / 1 1 1"),
           ("rzs", " / 1 / 10 / 0. 1. 0. / 1 1 1"),
           ("rm", " / xyz / 0. 0. 0. / 1. 1. 1."), ("rmmat", " / 1"),
           ("rmregion", " / r1"), ("rmpoint", " / compress"),
           ("filter", " / 1 0 0"),
           ("trans", " / 1 0 0 / 0. 0. 0. / 1. 1. 1."),
           ("rotatept", " / 1 0 0 / nocopy / 0. 0. 0. / 45. 0."),
           ("rotateln", " / 1 0 0 / nocopy / 0. 0. 0. / 0. 0. 1. / 45. / 0. 0. 0."),
           ("scale", " / 1 0 0 / relative / xyz / 0. 0. 0. / 2. 2. 2."),
           ("connect", ""), ("recon", " / 0"), ("smooth", ""),
           ("massage", " / 1. 0.1 0.1"), ("crush_thin_tets", " / 1."),
           ("radapt", " / position / 1 0 0 / a / linear"),
           ("lower_d", " / lower_d_create")]
    write(work, "cc05_no_mesh.lgi", [c + r for c, r in CUR] + [
        "cmo / create / mo / / / tet", PTS, "cmo / delete / mo",
        "filter / 1 0 0", "setpts",
        "cmo / create / mo_2 / / / tet", PTS, "filter / 1 0 0",
        "cmo / printatt / mo_2 / xic / minmax", "finish"])
    no = "ERROR %s: there is no current mesh object."
    E["cc05_no_mesh"] = {
        "has": [" xic                0.000000000E+00  1.000000000E+00"],
        "lacks": ["Segmentation fault", "FATAL"],
        "count": {no % c: 1 + (c in ("filter", "setpts")) for c, r in CUR}}

    EMPTY = ("setpts", "rm", "rotatept", "smooth", "massage",
             "crush_thin_tets")
    write(work, "cc06_no_vertices.lgi", [
        "cmo / create / mo / / / tet"] +
        [c + r for c, r in CUR if c in EMPTY] + [
        "cmo / create / mo_2 / / / tet", PTS,
        "cmo / printatt / mo_2 / xic / minmax", "finish"])
    E["cc06_no_vertices"] = {
        "has": [" xic                0.000000000E+00  1.000000000E+00"],
        "lacks": ["Segmentation fault", "FATAL"],
        "count": {"ERROR %s: mesh object mo has no vertices." % c: 1
                  for c in EMPTY}}

    write(work, "cc07_quad_count.lgi", [
        "cmo / create / mo / / / quad",
        "quadxy / 2.5 3 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0.",
        "quadxyz / 3 3 0 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0."
        " / 0. 0. 1. / 1. 0. 1. / 1. 1. 1. / 0. 1. 1.",
        "quadxy / 4 3 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0.",
        "cmo / create / mo_2 / / / tet", PTS,
        "memory / verify", "cmo / status / mo / brief", "finish"])
    E["cc07_quad_count"] = {
        "has": ["ERROR quadxy: the numbers of points must be whole and 1 or more.",
                "  They were read as 0 3",
                "ERROR quadxyz: the numbers of points must be whole and 1 or more.",
                "  They were read as 3 3 0", "QUADXY GENERATED POINTS         1 TO        12"],
        "lacks": ["overwritten", "Segmentation fault"], "count": {}}

    write(work, "cc08_no_cells.lgi", [
        "cmo / create / mo / / / hex",
        "createpts / brick / xyz / 3 3 3 / 0. 0. 0. / 1. 1. 1. / 1 1 1",
        "cmo / setatt / mo / imt / 1 0 0 / 1",
        "cmo / setatt / mo / itetclr / 1 0 0 / 1",
        "extract / surfmesh / 1 0 0 / mo_right / mo",
        "cmo / create / mo_none / / / hex",
        "extract / surfmesh / 1 0 0 / mo_surf / mo_none",
        "extract / plane / threepts / 0. 0. .5 / 1. 0. .5 / 0. 1. .5 / 1 0 0"
        " / mo_cut / mo_none",
        "cmo / status / mo_surf / brief", "cmo / status / mo_cut / brief",
        "cmo / printatt / mo_right / xic / minmax",
        "finish"])
    E["cc08_no_cells"] = {
        "has": ["Mesh Object does not exist: mo_surf",
                "Mesh Object does not exist: mo_cut",
                " xic                0.000000000E+00  1.000000000E+00"],
        "lacks": ["Segmentation fault", "FATAL"],
        "count": {"ERROR extract: mesh object mo_none has no cells.": 2}}

    write(work, "cc09_small_number.lgi", [
        "cmo / create / mo / / / tet", PTS,
        "cmo / addatt / mo / a / vdouble / scalar / nnodes",
        "cmo / setatt / mo / a / 1,1,1 / 1.25e-150",
        "cmo / setatt / mo / a / 2,2,1 / -1.25e200",
        "cmo / printatt / mo / a / 1,2,1",
        "cmo / printatt / mo / a / minmax", "finish"])
    E["cc09_small_number"] = {
        "has": ["         1  1.2500E-150", "         2 -1.2500E+200",
                " a                 -1.25000000E+200"],
        "lacks": ["0-150", "0+200"], "count": {}}

    json.dump(E, open(os.path.join(work, "expect.json"), "w"), indent=1)


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
