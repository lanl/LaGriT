#!/usr/bin/env python3
"""check_read_vtu.py WORKDIR LOGDIR

Judges what read / vtu made of the .vtu files the decks rv*.lgi read
(Python 3, standard library only). A mesh object is seen through the
file dump / vtu or dump / avs writes of it. The .vtu files are read by
read_any below, with Python's own XML reader, in every encoding. What
to check is in the header lines of each deck, "# check: WHAT FILE ...":

  bytes A B              two files are the same byte for byte
  grid A.vtu B.vtu       B.vtu (written by LaGriT) has the points, the
                         cells and every array of A.vtu (the file read),
                         the same values; vertex and cell may be numbers
  points A.vtu B.vtu     the same points
  types F.vtu TYPE N TYPE N ...   so many cells of each type, only these
  positive F.vtu         no 3D cell has a negative volume
  negative F.vtu         some have, and LaGriT's WARNING gives their
                         number
  size F.vtu S           the cells' areas or volumes are positive and
                         add up to S
  arrays F.vtu WHERE A,B,...      the arrays of WHERE (vertex or cell)
  array F.vtu WHERE NAME TYPE NCOMP   its type and values per item
  list F.vtu WHERE NAME v1 v2 ...     its values, exactly
  text "..."             LaGriT's output has this text (notext: not)

LaGriT must also finish every deck. The picture of each deck is drawn
from the last .vtu file its checks name, one LaGriT wrote. Writes
LOGDIR/<deck>.check, LOGDIR/table.txt and LOGDIR/summary.html.
"""
import base64
import glob
import html
import os
import re
import struct
import sys
import xml.etree.ElementTree as ET

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "test_dump_vtu"))
from check_dump_vtu import Bad, need, sizes, picture, deck_text, VTK, FACES
E = html.escape


# VTK's types as Python's struct letters
LETTER = {"Int8": "b", "UInt8": "B", "Int16": "h", "UInt16": "H", "Int32": "i", "UInt32": "I",
          "Int64": "q", "UInt64": "Q", "Float32": "f", "Float64": "d"}


class Grid:
    """a .vtu file: points, cells (vertices from 0), types, pdata and
    cdata (name -> values), head (where, name -> type, values per item),
    pnames and cnames (names in the order of the file)"""


def load(path):
    """any uncompressed .vtu file as a Grid"""
    need(os.path.isfile(path), "no file " + os.path.basename(path))
    raw = open(path, "rb").read()
    k = raw.find(b"<AppendedData")
    data, encoding = b"", ""
    if k >= 0:                          # XML cannot hold the raw bytes
        a = raw.index(b">", k)
        encoding = "raw" if b'"raw"' in raw[k:a] else "base64"
        data = raw[raw.index(b"_", a) + 1:]
        raw = raw[:k] + b"</VTKFile>"
    root = ET.fromstring(raw)
    order = "<" if root.get("byte_order") == "LittleEndian" else ">"
    size, sizetype = (8, "Q") if root.get("header_type") == "UInt64" else (4, "I")

    def bits(s, n):
        """the first n bytes of base64 text s"""
        return base64.b64decode(s[:(n + 2) // 3 * 4])[:n]

    def values(x):
        letter = LETTER[x.get("type")]
        if x.get("format") == "ascii":
            return [float(v) if letter in "fd" else int(v) for v in (x.text or "").split()]
        if x.get("format") == "binary":
            s = "".join(x.text.split()).encode()
        else:
            s = data[int(x.get("offset")):]
        if x.get("format") == "appended" and encoding == "raw":
            n = struct.unpack(order + sizetype, s[:size])[0]
            b = s[size:size + n]
        else:
            n = struct.unpack(order + sizetype, bits(s, size))[0]
            b = bits(s, size + n)[size:]
        return list(struct.unpack("%s%d%s" % (order, n // struct.calcsize(letter), letter), b))

    piece = root.find("UnstructuredGrid/Piece")
    g = Grid()
    v = values(piece.find("Points/DataArray"))
    g.points = [tuple(v[i:i + 3]) for i in range(0, len(v), 3)]
    c = {x.get("Name"): values(x) for x in piece.find("Cells")}
    g.types = c["types"]
    g.cells = [c["connectivity"][a:b] for a, b in zip([0] + c["offsets"], c["offsets"])]
    g.head = {}
    for where, tag in (("vertex", "PointData"), ("cell", "CellData")):
        names, arrays = [], {}
        for x in piece.find(tag):
            if x.tag == "DataArray":
                names.append(x.get("Name"))
                arrays[names[-1]] = values(x)
                g.head[where, names[-1]] = (x.get("type"), int(x.get("NumberOfComponents", 1)))
        if where == "vertex":
            g.pnames, g.pdata = names, arrays
        else:
            g.cnames, g.cdata = names, arrays
    return g


def split(line):
    """the words of a check line; the one word of text and notext is the
    rest of the line, without its outer quotes"""
    what, rest = line.split(None, 1)
    if what in ("text", "notext"):
        return [what, rest[1:-1] if rest[0] == '"' else rest]
    return line.split()


def volumes3d(g):
    """the volumes of the 3D cells"""
    return [s for t, s in zip(g.types, sizes3(g)) if VTK[t] in FACES]


def sizes3(g):
    """sizes, with 0 for the points and lines"""
    keep = [(t, c) for t, c in zip(g.types, g.cells) if t > 3]
    types, cells = g.types, g.cells
    g.types, g.cells = [t for t, c in keep], [c for t, c in keep]
    s = iter(sizes(g))
    g.types, g.cells = types, cells
    return [next(s) if t > 3 else 0.0 for t in types]


def grid(a, b):
    """what is in grid a must be in grid b"""
    need(a.points == b.points, "other points")
    need(a.types == b.types, "other cell types")
    need(a.cells == b.cells, "other vertices of a cell")
    for where, x, y in (("vertex", a.pdata, b.pdata), ("cell", a.cdata, b.cdata)):
        for name in x:
            need(name in y, "no %s attribute %s" % (where, name))
            need(a.head[where, name][1] == b.head[where, name][1], name + ": values per item")
            real = [h[where, name][0].startswith("Float") for h in (a.head, b.head)]
            need(real[0] == real[1], name + ": real or integer?")
            need(x[name] == y[name], name + ": other values")


def one_check(w, work, text):
    """one check, its words w; raises Bad"""
    what = w[0]
    path = [os.path.join(work, x) for x in w]
    if what == "text":
        need(w[1] in text, "LaGriT did not say it")
    elif what == "notext":
        need(w[1] not in text, "LaGriT said it")
    elif what == "bytes":
        for x, p in zip(w[1:], path[1:]):
            need(os.path.isfile(p), "no file " + x)
        need(open(path[1], "rb").read() == open(path[2], "rb").read(), "the files differ")
    elif what == "grid":
        grid(load(path[1]), load(path[2]))
    elif what == "points":
        need(load(path[1]).points == load(path[2]).points, "other points")
    else:
        g = load(path[1])
        if what == "types":
            n = {}
            for t in g.types:
                n[VTK[t]] = n.get(VTK[t], 0) + 1
            need(n == {k: int(v) for k, v in zip(w[2::2], w[3::2])}, "they are %s" % n)
        elif what == "positive":
            need(min(volumes3d(g)) > 0, "a volume of %r" % min(volumes3d(g)))
        elif what == "negative":
            n = sum(v < 0 for v in volumes3d(g))
            need(n > 0, "none is negative")
            need("WARNING: read/vtu: %d cells have a negative volume" % n in text,
                 "%d are; LaGriT did not say so" % n)
        elif what == "size":
            s = sizes(g)
            need(min(s) > 0, "a cell of negative size")
            need(abs(sum(s) - float(w[2])) < 1e-12 * float(w[2]), "together %r" % sum(s))
        else:
            where, names = w[2], g.pnames if w[2] == "vertex" else g.cnames
            if what == "arrays":
                need(names == w[3].split(","), "they are " + ",".join(names))
            elif what == "array":
                need(g.head.get((where, w[3])) == (w[4], int(w[5])),
                     "it is %s" % (g.head.get((where, w[3])),))
            elif what == "list":
                v = (g.pdata if where == "vertex" else g.cdata).get(w[3])
                want = [float(x) if re.search("[.e]", x) else int(x) for x in w[4:]]
                need(v == want, "values %s" % v)
            else:
                raise SystemExit("unknown check: " + " ".join(w))


def main(work, logdir):
    rows, ok_all = [], True
    for deck in sorted(glob.glob(os.path.join(HERE, "rv[0-9]*.lgi"))):
        d = os.path.basename(deck)[:-4]
        about, checks = deck_text(deck)
        out = os.path.join(work, d + ".out")
        text = open(out, errors="replace").read() if os.path.isfile(out) else ""
        # without the deck's own comments, which LaGriT repeats, and
        # with single blanks: LaGriT breaks long lines
        flat = " ".join(" ".join(l for l in text.split("\n") if not l.startswith("#")).split())
        done = []
        if "LaGriT successfully completed" not in text:
            done.append(("LaGriT finishes the deck", "it did not"))
        for c in checks:
            try:
                one_check(split(c), work, flat)
                done.append((c, ""))
            except Bad as e:
                done.append((c, str(e)))
            except (ValueError, KeyError, IndexError, AttributeError, struct.error) as e:
                done.append((c, "cannot read it: %s: %s" % (type(e).__name__, e)))
        fails = [x for x in done if x[1]]
        pic = ""
        vtu = [w for c in checks for w in split(c)[1:3] if w.endswith(".vtu")
               and os.path.isfile(os.path.join(work, w))]
        if vtu:
            svg = d + ".svg"
            try:
                g = load(os.path.join(work, vtu[-1]))
                picture(g, os.path.join(logdir, d + "_picture.inp"), os.path.join(logdir, svg),
                        "%s: %s" % (d, vtu[-1]), "cell:case" if "case" in g.cnames else "mat")
                pic = '<a href="%s"><img src="%s" width="300"></a>' % (svg, svg)
            except Exception as e:
                pic = "(no picture: %s)" % E(str(e))
        res = "FAIL" if fails else "PASS"
        ok_all &= not fails
        with open(os.path.join(logdir, d + ".check"), "w") as f:
            f.write("result %s\n" % res)
            f.writelines("%s %s%s\n" % ("fail" if why else "ok", c, ": " + why if why else "")
                         for c, why in done)
        rows.append((d, res, done, pic, about))
        print("  %-4s  %-20s %2d checks%s" % (res, d, len(done), "".join(
            "\n        %s: %s" % x for x in fails[:4])))
    with open(os.path.join(logdir, "table.txt"), "w") as f:
        f.writelines("%s %s\n" % (r[0], r[1]) for r in rows)
    write_page(rows, logdir)
    n = sum(r[1] == "PASS" for r in rows)
    print("\npassed %d   failed %d" % (n, len(rows) - n))
    return 0 if ok_all else 1


def write_page(rows, logdir):
    o = ["""<!doctype html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>read / vtu</title>
<style>body{font-family:-apple-system,Helvetica,Arial,sans-serif;margin:16px;max-width:1100px;color:#1f2328;background:#fff}
p,li{font-size:14px;line-height:1.45}table{border-collapse:collapse;font-size:12px}td,th{border-bottom:1px solid #d0d7de;
padding:3px 6px;text-align:left;vertical-align:top}th{background:#f6f8fa}.PASS{color:#1a7f37;font-weight:600}
.FAIL{color:#cf222e;font-weight:600}summary{cursor:pointer}code{font-size:11px}</style></head><body>
<p style="margin:0 0 8px;font-size:13px"><a href="../../summary.html">&larr; all suites (top-level summary)</a></p>
<h1 style="font-size:20px">read / vtu: meshes from ParaView's files</h1>
<p><b>What it does:</b> decks 1 to 12 write a mesh with dump / vtu, read it back and write it again: the two files must be
the same byte for byte. Decks 14 to 19 read files VTK itself wrote (each encoding and type of number, voxels, a clipped
mesh); the checker reads the same file by itself and compares. Decks 20 to 22 are the forms of the command and the errors.
Each picture is drawn from a file LaGriT wrote after reading.</p>
<table><tr><th>deck</th><th>result</th><th>checks</th><th>the mesh that was read</th></tr>"""]
    for d, r, done, pic, about in rows:
        bad = "".join('<div class="FAIL">%s: %s</div>' % (E(c), E(why)) for c, why in done if why)
        good = "".join("<div>%s</div>" % E(c) for c, why in done if not why)
        o.append('<tr><td>%s<details><summary>What it does</summary>%s</details></td><td class="%s">%s</td>'
                 '<td>%s<details><summary>%d passed</summary><code>%s</code></details></td><td>%s</td></tr>'
                 % (E(d), E(about), r, r, bad, sum(not w for c, w in done), good, pic))
    o.append("</table></body></html>")
    open(os.path.join(logdir, "summary.html"), "w").write("\n".join(o) + "\n")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.exit(main(sys.argv[1], sys.argv[2]))
