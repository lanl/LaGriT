#!/usr/bin/env python3
"""lagrit_file.py: reads the files of dump / lagrit into Python.

    f = LagritFile("a.lg")
    f.glob    global values by name
    f.geom    geometries by name: [counts, surfaces, regions, mregions]
    f.names   names of the mesh objects, in the order of the file
    f.mo      f.mo[mesh object][attribute] = (head, values, info)
              head = type, rank, length, interpolation, persistence, ioflag,
                     length and rank as numbers
              values: list, or None for an attribute that is one value
              info = integer, real, character value, length, type

Binary files (64-bit integers, of the same byte order), ascii files with
17 digits and older ones with 13. To see a file as text:

    python3 -I lagrit_file.py a.lg [mesh object [attribute]]

Python 3, standard library only.
"""
import struct
import sys


class LagritFile:
    def __init__(self, name):
        b = open(name, "rb").read()
        self.p = 0                              # next record or line
        self.binary = b[:4] == struct.pack("<i", 8)
        if self.binary:                         # records: length, data, length
            self.rec, p = [], 0
            while p < len(b):
                n = struct.unpack_from("<i", b, p)[0]
                if n < 0 or b[p + 4 + n:p + 8 + n] != b[p:p + 4]:
                    raise ValueError("a record of the file is damaged")
                self.rec.append(b[p + 4:p + 4 + n])
                p += 8 + n
        else:
            self.rec = b.decode("latin-1").split("\n")
            if self.rec[-1] == "":
                self.rec.pop()
        self.new = not self.binary and "ascii17" in self.rec[0]
        self.wr = 25 if self.new else 20        # width of a real number
        self.globals()
        self.geometry()
        self.meshes()

    # ---- a record of a binary file, lines of an ascii file
    def unpack(self, fmt):
        v = struct.unpack("<" + fmt, self.rec[self.p])
        self.p += 1
        return [x.decode("latin-1").strip() if isinstance(x, bytes) else x for x in v]

    def fields(self, n, width, per, kind):
        """n values, per values in a line"""
        o = []
        if n == 0:                              # Fortran writes an empty line
            self.p += self.rec[self.p] == ""
        while len(o) < n:
            s = self.rec[self.p]
            self.p += 1
            o += [kind(s[i * width:(i + 1) * width]) for i in range(min(per, n - len(o)))]
        return o

    def names32(self, n, per=4):
        return self.fields(n, 32, per, str.strip)

    # ---- the three parts of the file
    def globals(self):
        if self.binary:
            n = self.unpack("q")[0]
            v = self.unpack("32sqq" * n)
            name, kind, at = v[0::3], v[1::3], v[2::3]
            c = self.unpack("3q")
            val = [self.unpack(k * 2 * m) if m else [] for k, m in zip(("q", "d", "32s"), c)]
        else:
            n = int(self.rec[0][:10])
            self.p = 1
            w, per = (21, 5) if self.new else (10, 10)
            name = self.names32(n)
            kind, at, c = [self.fields(m, w, per, int) for m in (n, n, 3)]
            val = [self.fields(2 * c[0], w, per, int),
                   self.fields(2 * c[1], 25 if self.new else 22, 5, float), self.names32(2 * c[2])]
        self.glob = {a: val[k - 1][2 * (i - 1)] for a, k, i in zip(name, kind, at)}

    def geometry(self):
        if self.binary:
            n = struct.unpack_from("<q", self.rec[self.p])[0]
            v = self.unpack("9q" + "32s" * n + "8q" * n)
            last, name = v[1:9], v[9:9 + n]
            count = [v[9 + n + 8 * i:17 + n + 8 * i] for i in range(n)]
        else:
            v = self.fields(9, 10, 9, int)
            n, last, name = v[0], v[1:], self.names32(v[0])
            count = [self.fields(8, 10, 9, int) for i in range(n)]
        if n:
            count[-1] = last                    # the first line has the last one
        self.geom = {}
        for g, c in zip(name, count):
            ns, nr, nm, _, _, lr, lm, ls = c
            surf, reg, mreg = [], [], []
            if self.binary:
                surf = self.unpack("32s" * 4 * ns + "%dd%dq" % (ls, ns) if ns else "")
                if ns:
                    reg = self.unpack("32s" * nr + "%dq" % (2 * nr) + "32s" * lr)
                if nm:
                    mreg = self.unpack("32s" * nm + "%dq" % (2 * nm) + "32s" * lm + "%dq" % nm)
            else:
                def ints(m):
                    return self.fields(m, 10, 9, int)
                if ns:
                    surf = [x for i in range(4) for x in self.names32(ns)]
                    surf += self.fields(ls, self.wr, 6, float) + ints(ns)
                if nr:
                    reg = self.names32(nr) + ints(nr) + ints(nr) + self.names32(lr)
                if nm:
                    mreg = self.names32(nm) + ints(nm) + ints(nm) + self.names32(lm) + ints(nm)
            self.geom[g] = [c, surf, reg, mreg]

    def meshes(self):
        self.head = self.unpack("5q") if self.binary else self.fields(5, 10, 10, int)
        self.mo, self.names = {}, []
        while self.p < len(self.rec):
            m = self.unpack("32s")[0] if self.binary else self.names32(1)[0]
            n = self.unpack("q")[0] if self.binary else self.fields(1, 5, 1, int)[0]
            self.names.append(m)
            self.mo[m] = dict(self.attribute() for i in range(n))

    def attribute(self):
        wide = 15
        if self.binary:
            h = self.unpack("32s" * 7 + "2q")
        else:
            h = self.names32(1) + self.names32(3) + self.names32(3)
            s = self.rec[self.p]
            self.p += 1
            h += [int(s[:10]), int(s[10:20])]
            wide = int(s[20:30].strip() or 15)
        n, v = max(1, h[7] * h[8]), None
        if h[1] == "VINT" or h[0] in ("isetwd", "xtetwd"):
            v = self.unpack("%dq" % n) if self.binary else self.fields(n, wide, 5, int)
        elif h[1] == "VDOUBLE":
            v = self.unpack("%dd" % n) if self.binary else self.fields(n, self.wr, 5, float)
        elif h[1] == "VCHAR":
            v = self.unpack("32s" * n) if self.binary else self.names32(n)
        if self.binary:
            info = self.unpack("qd32sqq")
        else:
            s = self.rec[self.p]
            self.p += 1
            a, b = (21, 12) if self.new else (10, 10)
            r = a + self.wr
            info = [int(s[:a]), float(s[a:r]), s[r:r + 32].strip(),
                    int(s[r + 32:r + 32 + b]), int(s[r + 32 + b:r + 32 + 2 * b])]
        return h[0], (h[1:], v, info)


if __name__ == "__main__":
    f = LagritFile(sys.argv[1])
    if len(sys.argv) > 3:
        print(*f.mo[sys.argv[2]][sys.argv[3]], sep="\n")
    elif len(sys.argv) > 2:
        for k, x in f.mo[sys.argv[2]].items():
            print("%-32s %-10s %8d x %d" % (k, x[0][0], x[0][6], x[0][7]))
    else:
        print("global values:", f.glob)
        for k, x in f.geom.items():
            print("geometry %s: %d surfaces, %d regions, %d mregions" % ((k,) + tuple(x[0][:3])))
        for k in f.names:
            print("mesh object %s: %d vertices, %d cells, %d attributes"
                  % (k, f.mo[k]["nnodes"][2][0], f.mo[k]["nelements"][2][0], len(f.mo[k])))
