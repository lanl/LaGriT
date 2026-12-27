#!/usr/bin/env python3
"""make_inputs.py WORKDIR

Writes the damaged files of the deck rv21_errors into WORKDIR: each is
vtk_ascii.vtu or vtk_raw.vtu with one thing changed. Also, for
rv14_encodings, vtk_apart64.vtu: vtk_base64.vtu with the size of each
array encoded apart from its values, as some programs write it.
(Python 3, standard library only)."""
import base64
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
work = sys.argv[1]
text = open(os.path.join(HERE, "vtk_ascii.vtu")).read()
raw = open(os.path.join(HERE, "vtk_raw.vtu"), "rb").read()


def write(name, data):
    with open(os.path.join(work, "bad_%s.vtu" % name), "wb") as f:
        f.write(data if isinstance(data, bytes) else data.encode())


def change(old, new):
    """text with old, which must be there once, replaced"""
    assert text.count(old) == 1, old
    return text.replace(old, new)


def array(name, new):
    """text with the values of the array called name replaced"""
    out, n = re.subn(r'(Name="%s"[^>]*>)[^<]*<' % name, r"\g<1> %s <" % new, text)
    assert n == 1, name
    return out


write("polyhedron", array("types", "12 42 13 10"))
write("polygon", array("types", "12 7 13 10"))
write("curved", array("types", "12 14 24 10"))
write("polydata", change('type="UnstructuredGrid"', 'type="PolyData"'))
write("text", "12 4 0 0 0\n1 0. 0. 0.\n")
write("empty", "")
write("pieces", change("</Piece>", '</Piece><Piece NumberOfPoints="0" NumberOfCells="0"></Piece>'))
write("vertex", array("connectivity", "0 1 2 3 4 5 6 7 4 5 6 7 8 1 5 9 2 6 10 1 9 5 12"))
write("offset", array("offsets", "8 14 19 23"))
write("short", array("perm", "1 2 3"))
write("long", array("imt1", " ".join(["1"] * 13)))
write("word", array("offsets", "8 five 19 23"))
write("cut", raw[:len(raw) // 2 + 700])
# the size before the first block of appended data, which is TimeValue;
# the points' block: find its offset
at = int(re.search(rb'Name="Points"[^>]*offset="(\d+)', raw).group(1))
k = raw.index(b"_", raw.index(b"<AppendedData")) + 1 + at
write("size", raw[:k] + b"\x07" + raw[k + 1:])
write("nocells", change('Name="offsets"', 'Name="something"'))
write("nopoints", change('NumberOfPoints="12"', 'NumberOfPoints="0"'))


def apart(m):
    """one base64 word: the 4 bytes of the size, then the rest"""
    b = base64.b64decode(m.group(2))
    return (m.group(1) + base64.b64encode(b[:4]) + base64.b64encode(b[4:]))


b64 = open(os.path.join(HERE, "vtk_base64.vtu"), "rb").read()
b64, n = re.subn(rb'(format="binary"[^>]*>\s*)([A-Za-z0-9+/=]+)', apart, b64)
assert n > 10
open(os.path.join(work, "vtk_apart64.vtu"), "wb").write(b64)
