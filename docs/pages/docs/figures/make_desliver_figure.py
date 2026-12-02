#!/usr/bin/env python3
"""make_desliver_figure.py: draws desliver_sliver.svg for connect_notes.md
(Python 3, standard library). Run it in this folder:

    python3 -I make_desliver_figure.py

Four points A B C D nearly on one circle in a plane, a vertex T above
and U below. Exploded view: the tets on top of the group are lifted, the
tets below lowered, so the gap between them shows.
  left:   the near-tie group seen from above: two diagonals, both Delaunay
          to round-off
  middle: connect / exact / desliver, 0: the tets above use diagonal AC,
          those below use BD; the sliver ABCD fills the gap between them
  right:  connect / exact (desliver): a 3-2 flip on edge AC (in the
          sliver and the two tets above) replaces those three tets by
          two that use BD, as below; no sliver
"""
import math

W, H = 900, 480
A, B, C, D = (0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0)
T, U = (0.5, 0.5, 0.8), (0.5, 0.5, -0.8)
NAME = {A: "A", B: "B", C: "C", D: "D", T: "T", U: "U"}
BLUE, GOLD, RED, GRAY = "#2b6cb0", "#b7791f", "#c53030", "#444"


def proj(p, ox, oy, lift=0.0, s=120):
    x, y, z = p
    return ox + s * (x + 0.55 * y), oy - s * (z + lift + 0.32 * y)


def poly(pts, fill, op, stroke=GRAY, sw=1.2, dash=None):
    return ('<polygon points="%s" fill="%s" fill-opacity="%s" stroke="%s" stroke-width="%s"%s/>'
            % (" ".join("%.1f,%.1f" % q for q in pts), fill, op, stroke, sw,
               ' stroke-dasharray="%s"' % dash if dash else ""))


def line(p, q, col=GRAY, sw=1.3, dash=None):
    return ('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s" stroke-width="%s"%s/>'
            % (p[0], p[1], q[0], q[1], col, sw, ' stroke-dasharray="%s"' % dash if dash else ""))


def text(p, s, size=13, col="#111", anchor="middle", weight="normal"):
    return ('<text x="%.1f" y="%.1f" font-size="%d" fill="%s" text-anchor="%s" font-weight="%s">%s</text>'
            % (p[0], p[1], size, col, anchor, weight, s))


def layer(o, ox, oy, apex, diag, lift, col):
    """two tets: apex over the quad cut along diag (a pair of opposite
    corners), drawn lifted by lift"""
    a, c = diag
    others = [p for p in (A, B, C, D) if p not in diag]
    P = lambda p: proj(p, ox, oy, lift)
    for q in others:
        o.append(poly([P(a), P(c), P(q)], col, 0.18))
    for q in (A, B, C, D):
        o.append(line(P(apex), P(q), col, 1.1))
    o.append(line(P(a), P(c), col, 2.4))
    for q in (A, B, C, D, apex):
        o.append('<circle cx="%.1f" cy="%.1f" r="3" fill="#111"/>' % P(q))
    for q in (A, B, C, D):
        x, y = P(q)
        dx = -12 if q in (A, D) else 12
        o.append(text((x + dx, y + 4), NAME[q], 12, "#333"))
    x, y = P(apex)
    o.append(text((x, y - 8 if apex == T else y + 17), NAME[apex], 12, "#333"))


def main():
    o = ['<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 %d %d" '
         'font-family="Helvetica, Arial, sans-serif">' % (W, H, W, H),
         '<rect width="%d" height="%d" fill="#fff"/>' % (W, H)]
    # left: the group from above
    cx, cy, r = 120, 220, 70
    o.append(text((cx, 30), "the near-tie group, from above", 13, "#111", weight="bold"))
    o.append('<circle cx="%d" cy="%d" r="%d" fill="none" stroke="#999" stroke-dasharray="4,3"/>' % (cx, cy, r))
    Q = {}
    for p, ang in ((A, 225), (B, 315), (C, 45), (D, 135)):
        Q[p] = (cx + r * math.cos(math.radians(ang)), cy - r * math.sin(math.radians(ang)))
    o.append(poly([Q[A], Q[B], Q[C], Q[D]], "#888", 0.06))
    o.append(line(Q[A], Q[C], GOLD, 2.4))
    o.append(line(Q[B], Q[D], BLUE, 2.4))
    for p, (x, y) in Q.items():
        o.append('<circle cx="%.1f" cy="%.1f" r="3.5" fill="#111"/>' % (x, y))
        o.append(text((x + (-12 if p in (A, D) else 12), y + (16 if p in (A, B) else -6)), NAME[p], 12))
    for k, s in enumerate(("A B C D on one circle to round-off:",
                           "either diagonal is Delaunay;",
                           "the last bits of the coordinates",
                           "decide, separately for the tets",
                           "above (T) and below (U)")):
        o.append(text((cx, 320 + 15 * k), s, 11, "#333"))
    # middle: desliver, 0
    ox, oy = 255, 250
    o.append(text((ox + 115, 30), "connect / exact / desliver, 0", 13, "#111", weight="bold"))
    layer(o, ox, oy, T, (A, C), 0.55, GOLD)
    layer(o, ox, oy, U, (B, D), -0.55, BLUE)
    P = lambda p: proj(p, ox, oy)
    o.append(poly([P(A), P(B), P(C), P(D)], RED, 0.25, RED, 1.6))
    o.append(line(P(A), P(C), GOLD, 1.6, "5,3"))
    o.append(line(P(B), P(D), BLUE, 1.6, "5,3"))
    o.append(text((ox + 205, oy - 10), "sliver ABCD", 12, RED, "start", "bold"))
    o.append(text((ox + 205, oy + 5), "volume ~1e-17 of", 11, RED, "start"))
    o.append(text((ox + 205, oy + 19), "its size", 11, RED, "start"))
    o.append(text((ox + 115, H - 18), "above: diagonal AC; below: BD; the sliver fills the gap", 11, "#333"))
    # right: after the 3-2 flip
    ox = 600
    o.append(text((ox + 115, 30), "connect / exact (desliver)", 13, "#111", weight="bold"))
    layer(o, ox, oy, T, (B, D), 0.55, BLUE)
    layer(o, ox, oy, U, (B, D), -0.55, BLUE)
    P = lambda p: proj(p, ox, oy)
    o.append(poly([P(A), P(B), P(C), P(D)], "#fff", 0, "#aaa", 1, "2,3"))
    o.append(text((ox + 115, H - 32), "3-2 flip on edge AC: ABCD, TABC, TACD", 11, "#333"))
    o.append(text((ox + 115, H - 18), "become TABD, TBCD; no sliver", 11, "#333"))
    o.append('<defs><marker id="ar" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" '
             'markerHeight="7" orient="auto"><path d="M0,0 L10,5 L0,10 z" fill="#111"/></marker></defs>')
    o.append('<line x1="560" y1="250" x2="595" y2="250" stroke="#111" stroke-width="1.6" marker-end="url(#ar)"/>')
    o.append("</svg>")
    open("desliver_sliver.svg", "w").write("\n".join(o) + "\n")


if __name__ == "__main__":
    main()
