#!/usr/bin/env python3
"""make_rotatept_figures.py: draws the figures of the manual page ROTATEPT
and of its demo, in the current folder:

  rotatept_steps.svg    theta about y, then phi about z
  rotatept_change.svg   theta before and after the change of Dec 2026
  rotatept_demo.svg     the vertices of the demo

Positions are computed with the same formulas as LaGriT's. Python 3,
standard library only."""
import math

AZ, EL = math.radians(-50), math.radians(20)          # where we look from
VIEW = (math.cos(EL) * math.cos(AZ), math.cos(EL) * math.sin(AZ), math.sin(EL))
FONT = 'font-family="Helvetica,Arial,sans-serif"'
NAVY, RED, GREEN, GRAY, INK = "#0b5394", "#c0392b", "#1a7f37", "#8c959f", "#1f2328"


def proj(p, o, s):
    """a point on the page: o the place of the center, s the scale"""
    u = -p[0] * math.sin(AZ) + p[1] * math.cos(AZ)
    v = -p[0] * math.sin(EL) * math.cos(AZ) - p[1] * math.sin(EL) * math.sin(AZ) + p[2] * math.cos(EL)
    return o[0] + s * u, o[1] - s * v


def turn(p, theta, phi):
    """the new rotatept: theta about y (+z toward +x), then phi about z"""
    t, f = math.radians(theta), math.radians(phi)
    x, y, z = p[0] * math.cos(t) + p[2] * math.sin(t), p[1], -p[0] * math.sin(t) + p[2] * math.cos(t)
    return x * math.cos(f) - y * math.sin(f), x * math.sin(f) + y * math.cos(f), z


def tilt(p, theta):
    """the old rotatept: theta added to each vertex's own angle from z"""
    r = math.sqrt(sum(c * c for c in p))
    if r < 1e-12:
        return p
    a, f = math.acos(p[2] / r) + math.radians(theta), math.atan2(p[1], p[0])
    return r * math.sin(a) * math.cos(f), r * math.sin(a) * math.sin(f), r * math.cos(a)


def pts(P, o, s):
    return " ".join("%.1f,%.1f" % proj(p, o, s) for p in P)


def text(x, y, t, size=13, color=INK, bold=False, anchor="start"):
    return '<text x="%.1f" y="%.1f" font-size="%d" fill="%s" text-anchor="%s"%s>%s</text>' % (
        x, y, size, color, anchor, ' font-weight="bold"' if bold else "", t)


def axes(o, s, n=1.95, about="", color=GRAY):
    """x, y, z; the axis a step turns about in its color, y longer"""
    out = []
    for d, name in (((1, 0, 0), "x"), ((0, 1, 0), "y"), ((0, 0, 1), "z")):
        m = n * (1.3 if name == "y" else 1.0)
        a, b = proj((0, 0, 0), o, s), proj([m * c for c in d], o, s)
        on = name == about
        out.append('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s" stroke-width="%s" marker-end="url(#%s)"/>'
                   % (a + b + ((color, 3, {RED: "r", GREEN: "g"}[color]) if on else (GRAY, 1.2, "ax"))))
        q = proj([(m + 14.4 / s) * c for c in d], o, s)
        out.append(text(q[0], q[1] + 4, name, 14, color if on else "#57606a", True, "middle"))
    return out


def arc(f, a, b, o, s, color):
    """the path of f(angle), a to b, with an arrow head"""
    P = [f(a + (b - a) * i / 40.0) for i in range(41)]
    return '<polyline points="%s" fill="none" stroke="%s" stroke-width="2.6" marker-end="url(#%s)"/>' % (
        pts(P, o, s), color, {RED: "r", GREEN: "g"}[color])


def surface(lo, hi, n):
    """the outside of a box as n x n quads a side: (4 corners, side)"""
    F = []
    for k in range(3):
        i, j = [m for m in range(3) if m != k]
        for e, c in enumerate((lo[k], hi[k])):
            for a in range(n):
                for b in range(n):
                    q = []
                    for da, db in ((0, 0), (1, 0), (1, 1), (0, 1)):
                        p = [0, 0, 0]
                        p[k], p[i], p[j] = c, lo[i] + (hi[i] - lo[i]) * (a + da) / n, lo[j] + (hi[j] - lo[j]) * (b + db) / n
                        q.append(tuple(p))
                    F.append((q, 2 * k + e))
    return F


#        -x         +x         -y         +y         -z         +z
FILL = ["#9ec5e8", "#6fa8dc", "#b6d3ee", "#9ec5e8", "#c9daf0", "#f6b26b"]


def solid(F, move, o, s, ghost=False):
    """a moved surface, far quads first; ghost: dashed box edges only"""
    out = []
    G = [([move(p) for p in q], side) for q, side in F]
    G.sort(key=lambda g: sum(sum(c * v for c, v in zip(p, VIEW)) for p in g[0]))
    for q, side in G:
        if ghost:
            out.append('<polygon points="%s" fill="none" stroke="%s" stroke-width="1" stroke-dasharray="4 3"/>' % (pts(q, o, s), GRAY))
        else:
            out.append('<polygon points="%s" fill="%s" fill-opacity=".93" stroke="%s" stroke-width=".9" stroke-linejoin="round"/>' % (pts(q, o, s), FILL[side], NAVY))
    return out


def page(w, h, body):
    mark = "".join('<marker id="%s" viewBox="0 0 10 10" refX="7" refY="5" markerWidth="%s" markerHeight="%s" orient="auto-start-reverse">'
                   '<path d="M0 0L10 5L0 10z" fill="%s"/></marker>' % (i, m, m, c)
                   for i, c, m in (("ax", GRAY, 7), ("r", RED, 4.5), ("g", GREEN, 4.5)))
    return ('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d" %s><defs>%s</defs>'
            '<rect width="100%%" height="100%%" fill="#fff"/>%s</svg>\n' % (w, h, w, h, FONT, mark, "".join(body)))


def center(o):
    return ['<circle cx="%.1f" cy="%.1f" r="4" fill="%s"/>' % (o + (INK,))]


def steps():
    """start; theta about y; phi about z"""
    TH, PH, s = 60, 40, 80
    F = surface((-.3, -.3, .75), (.3, .3, 1.75), 1)
    b, W = [], 330
    for k, (title, sub) in enumerate((("Start", "center = xcen, ycen, zcen"),
                                      ("1. Turn by theta about the y axis", "+z toward +x; here theta = %d" % TH),
                                      ("2. Turn by phi about the z axis", "+x toward +y; here phi = %d" % PH))):
        o = (k * W + 120.0, 240.0)
        b += [text(k * W + 16, 26, title, 15, INK, True), text(k * W + 16, 46, sub, 13, "#57606a")]
        b += axes(o, s, 1.95, *(("", GRAY), ("y", RED), ("z", GREEN))[k])
        if k:
            b.append('<line x1="%d" y1="14" x2="%d" y2="312" stroke="#d0d7de"/>' % (k * W, k * W))
        if k == 0:
            b += solid(F, lambda p: p, o, s)
        elif k == 1:
            b += solid(F, lambda p: p, o, s, True) + solid(F, lambda p: turn(p, TH, 0), o, s)
            b.append(arc(lambda a: turn((0, 0, 2.0), a, 0), 6, TH - 4, o, s, RED))
            q = proj(turn((0, 0, 2.2), TH * .5, 0), o, s); b.append(text(q[0], q[1], "theta", 14, RED, True))
        else:
            b += solid(F, lambda p: turn(p, TH, 0), o, s, True) + solid(F, lambda p: turn(p, TH, PH), o, s)
            r = 1.75
            f = lambda a: (r * math.cos(math.radians(a)), r * math.sin(math.radians(a)), 0)
            b.append(arc(f, 4, PH - 4, o, s, GREEN))
            q = proj(f(PH * .5), o, s); b.append(text(q[0] + 10, q[1] + 10, "phi", 14, GREEN, True))
        b += center(o)
    b.append(text(16, 338, "The orange side starts on top. Distances and volumes do not change. Dashed: the position before the step.", 13, "#57606a"))
    open("rotatept_steps.svg", "w").write(page(3 * W, 352, b))


def change():
    """a block with the center in its middle: before, now"""
    TH, s, W = 30, 92, 330
    F = surface((-.8, -.8, -.8), (.8, .8, .8), 6)
    b = []
    for k, (title, sub, mv) in enumerate((("Start", "center in the middle of the block", lambda p: p),
                                          ("Before: each vertex tilted away from z", "theta = %d: the block changes shape" % TH, lambda p: tilt(p, TH)),
                                          ("Now: the block is turned", "theta = %d: the shape stays the same" % TH, lambda p: turn(p, TH, 0)))):
        o = (k * W + 140.0, 222.0)
        b += [text(k * W + 16, 26, title, 15, INK, True), text(k * W + 16, 46, sub, 13, "#57606a")]
        if k:
            b.append('<line x1="%d" y1="14" x2="%d" y2="346" stroke="#d0d7de"/>' % (k * W, k * W))
        b += axes(o, s, 1.6) + solid(F, mv, o, s)
    open("rotatept_change.svg", "w").write(page(3 * W, 356, b))


def demo():
    """the demo: createpts/rtz/9,5,2, turned by phi 30, then theta 15"""
    P = [[r * 1.25 * math.cos(math.radians(a)), r * 1.25 * math.sin(math.radians(a)), z]
         for z in (0, 2) for a in (0, 90, 180, 270) for r in range(9)]
    b, W, s = [], 330, 10
    for k, (title, sub, th, ph) in enumerate((("Start", "9 x 5 x 2 vertices, 4 arms", 0, 0), ("theta 0, phi 30", "turned about z", 0, 30),
                                              ("then theta 15, phi 0", "turned about y: the arms stay straight", 15, 0))):
        P = [turn(p, th, ph) for p in P]
        o = (k * W + 150.0, 200.0)
        b += [text(k * W + 16, 26, title, 15, INK, True), text(k * W + 16, 46, sub, 13, "#57606a")]
        if k:
            b.append('<line x1="%d" y1="14" x2="%d" y2="330" stroke="#d0d7de"/>' % (k * W, k * W))
        b += axes(o, s, 12)
        for q in range(8):                    # a line along each arm, bottom and top
            b.append('<polyline points="%s" fill="none" stroke="#9ec5e8" stroke-width="1.5"/>' % pts(P[9 * q:9 * q + 9], o, s))
        b += ['<circle cx="%.1f" cy="%.1f" r="3.4" fill="%s"/>' % (proj(p, o, s) + ("#d9730d" if i > 35 else NAVY,)) for i, p in enumerate(P)]
    b.append(text(16, 338, "Blue: the vertices that start at z = 0. Orange: those that start at z = 2.", 13, "#57606a"))
    open("rotatept_demo.svg", "w").write(page(3 * W, 352, b))


steps()
change()
demo()
