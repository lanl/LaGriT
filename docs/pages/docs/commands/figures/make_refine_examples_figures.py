"""make_refine_examples_figures.py LAGRIT [WORK]: runs the examples of
REFINE_examples.md and draws their figures (refine_example_*.svg).

The decks are taken from the page itself: the text block that follows a line
with the name of a file in backquotes and a colon (`input.lgi`:). Each
example runs in WORK/exampleN. Prints the numbers of the tables. Python 3
standard library only; uses the mesh reader and the drawing tools of
test/suite.
"""
import math
import os
import re
import subprocess
import sys
HERE = os.path.dirname(os.path.abspath(__file__))
SUITE = os.path.join(HERE, '..', '..', '..', '..', '..', 'test', 'suite')
sys.path[:0] = [os.path.join(SUITE, 'test_refine'),
                os.path.join(SUITE, 'cv_dual_tools')]
import refinelib as R  # noqa: E402
from svgdraw import Svg  # noqa: E402

PAGE = os.path.join(HERE, '..', 'REFINE_examples.md')
GOOD, FAIR, POOR = '#dbe8f5', '#f6b26b', '#d9402f'     # by smallest angle


def decks():
    """{example number: {file name: its text}}, from the page."""
    out = {}
    s = open(PAGE, encoding='utf-8').read()
    for part in re.split(r'<a name="example-', s)[1:]:
        n = int(part.split('"')[0])
        out[n] = dict(re.findall(r'^`([\w.]+)`:\n\n```\n(.*?)^```', part,
                                 re.M | re.S))
    return out


def run(exe, work, n, files):
    """Write the files of example n and run its input.lgi."""
    d = os.path.join(work, 'example%d' % n)
    os.makedirs(d, exist_ok=True)
    for name, text in files.items():
        with open(os.path.join(d, name), 'w') as f:
            f.write(text)
    # the checks read the details of the reports: mode / verbose / on
    with open(d + '/input.lgi') as i, open(d + '/screen.txt', 'w') as o:
        subprocess.run([exe], input='mode / verbose / on\n' + i.read(),
                       text=True, stdout=o, stderr=o, cwd=d, check=True)
    s = open(d + '/screen.txt').read()
    if 'successfully completed' not in s or re.search(
            r'^ *(ERROR|error in command)', s, re.M):
        sys.exit('example %d has an ERROR: %s/screen.txt' % (n, d))
    return d


def angles(p):
    """The three angles of a triangle, in degrees, at p[0], p[1], p[2]."""
    out = []
    for i in range(3):
        a, b = (R.sub(p[(i + k) % 3], p[i]) for k in (1, 2))
        out.append(math.degrees(math.atan2(R.norm(R.cross(a, b)),
                                           R.dot(a, b))))
    return out


def measure(mesh):
    """Counts and quality of a triangle mesh. An edge between two triangles
    is Delaunay if the two angles that face it add up to 180 degrees or
    less; the Voronoi center of a boundary triangle is inside if the angle
    that faces the boundary is 90 degrees or less."""
    P, T = mesh[:2]
    edge, small, ratio = {}, [], []
    for t in T:
        p = [P[i] for i in t]
        a = angles(p)
        small.append(min(a))
        ratio.append(R.aspect(p))
        for i in range(3):
            k = tuple(sorted((t[(i + 1) % 3], t[(i + 2) % 3])))
            edge.setdefault(k, []).append(a[i])
    return {'vertices': len({i for t in T for i in t}), 'triangles': len(T),
            'smallest angle': min(small),
            'under 20 degrees': sum(a < 20 for a in small),
            'worst aspect ratio': min(ratio),
            'mean aspect ratio': sum(ratio) / len(ratio),
            'longest edge': max(math.dist(P[a], P[b]) for a, b in edge),
            'not Delaunay': sum(len(a) == 2 and sum(a) > 180 + 1e-7
                                for a in edge.values()),
            'obtuse at the boundary': sum(len(a) == 1 and a[0] > 90 + 1e-7
                                          for a in edge.values())}


def draw(svg, mesh, box, x, y, w, title='', width=.7):
    """Draw the part of a triangle mesh in box (x0, y0, x1, y1) with its
    top left corner at (x, y), w wide, colored by smallest angle. Returns
    the height."""
    P, T = mesh[:2]
    s = w / (box[2] - box[0])
    h = s * (box[3] - box[1])
    if title:
        svg.text(x, y + 14, title, 14, bold=True)
        y += 22

    def at(p):
        return x + s * (p[0] - box[0]), y + h - s * (p[1] - box[1])
    # one path for each color keeps the file small
    path = {GOOD: [], FAIR: [], POOR: []}
    for t in T:
        p = [P[i] for i in t]
        if all(box[0] <= q[0] <= box[2] and box[1] <= q[1] <= box[3]
               for q in p):
            a = min(angles(p))
            c = POOR if a < 20 else FAIR if a < 30 else GOOD
            path[c].append('M' + 'L'.join('%.1f,%.1f' % at(q)
                                          for q in p) + 'Z')
    for c, d in path.items():
        if d:
            svg.items.append('<path d="%s" fill="%s" stroke="#3b4a5a" '
                             'stroke-width="%.2f" stroke-linejoin="round"/>'
                             % (''.join(d), c, width))
    return h + (22 if title else 0)


def read_cells(path):
    """The Voronoi cells in ROOT_cells.vtu, written by cv_dual with
    vtu_format,ascii: a list of (vertex number, area, corners)."""
    s = open(path).read()

    def array(name):
        return re.search(r'Name="%s"[^>]*>(.*?)</DataArray>' % name, s,
                         re.S).group(1).split()
    x = [float(v) for v in array('Points')]
    conn = [int(v) for v in array('connectivity')]
    out, k = [], 0
    for v, a, end in zip(array('vertex'), array('volume'), array('offsets')):
        out.append((int(v), float(a), [(x[3 * i], x[3 * i + 1])
                                       for i in conn[k:int(end)]]))
        k = int(end)
    return out


# the colors of five classes of Voronoi cells, small to large
NO_WEIGHT = '#808080'
BLUES = ('#eff3ff', '#c6dbef', '#9ecae1', '#6baed6', '#3182bd')


def draw_cells(svg, cells, areas, box, x, y, w, width):
    """Draw the Voronoi cells that touch box, colored by area (areas: the
    upper ends of the first four classes) and cut off at the edge of box,
    w wide with the top left corner at (x, y). Returns the function that
    puts a point of the mesh on the page, and the height."""
    s = w / (box[2] - box[0])
    h = s * (box[3] - box[1])

    def at(p):
        return x + s * (p[0] - box[0]), y + h - s * (p[1] - box[1])
    path = [[] for c in BLUES]
    for v, area, p in cells:
        if (max(q[0] for q in p) > box[0] and min(q[0] for q in p) < box[2]
                and max(q[1] for q in p) > box[1]
                and min(q[1] for q in p) < box[3]):
            k = sum(area > a for a in areas)
            path[k].append('M' + 'L'.join('%.1f,%.1f' % at(q)
                                          for q in p) + 'Z')
    name = 'cut%d' % len(svg.items)
    svg.items.append('<clipPath id="%s"><rect x="%.1f" y="%.1f" width="%.1f" '
                     'height="%.1f"/></clipPath>' % (name, x, y, w, h))
    svg.items.append('<g clip-path="url(#%s)">' % name)
    for d, c in zip(path, BLUES):
        svg.items.append('<path d="%s" fill="%s" stroke="#1f3b57" '
                         'stroke-width="%.2f" stroke-linejoin="round"/>'
                         % (''.join(d), c, width))
    svg.items.append('</g>')
    return at, h


def center(p):
    """The center of the circle through the three corners of a triangle:
    a vertex of the Voronoi cells."""
    (ax, ay), (bx, by), (cx, cy) = (q[:2] for q in p)
    bx, by, cx, cy = bx - ax, by - ay, cx - ax, cy - ay
    d = 2 * (bx * cy - by * cx)
    b, c = bx * bx + by * by, cx * cx + cy * cy
    return ax + (cy * b - by * c) / d, ay + (bx * c - cx * b) / d


def edge_weights(P, T):
    """For each edge of a triangle mesh, the length of the edge of the
    Voronoi cells that crosses it, over its own length. 0: no weight."""
    ends = {}
    for t in T:
        c = center([P[i] for i in t])
        for k in range(3):
            ends.setdefault(frozenset((t[k - 1], t[k])), []).append(c)
    out = {}
    for e, c in ends.items():
        a, b = (P[i] for i in e)
        if len(c) == 1:         # on the boundary: to the middle of the edge
            c = c + [((a[0] + b[0]) / 2, (a[1] + b[1]) / 2)]
        out[e] = math.dist(c[0], c[1]) / math.dist(a[:2], b[:2])
    return out


def voronoi(mesh, cells, areas, whole, box, path, unit='km2'):
    """The Voronoi cells of the mesh in the box whole, and those in the
    small box enlarged, with the triangles and the vertices over them."""
    P, T = mesh[:2]
    svg = Svg(1000, 600)
    svg.text(8, 18, 'Voronoi cells, one for each vertex', 14, bold=True)
    at, h = draw_cells(svg, cells, areas, whole, 8, 26, 470, .25)
    X, Y, W = 520, 26, 470
    svg.text(X, 18, 'the box, enlarged, with the triangles', 14, bold=True)
    to, H = draw_cells(svg, cells, areas, box, X, Y, W, 1.8)
    del svg.items[-1]
    # the edges of the triangles; gray where the coefficient is zero
    lines = {NO_WEIGHT: [], '#d9402f': []}
    for e, weight in edge_weights(P, T).items():
        a, b = (P[i] for i in e)
        if (max(a[0], b[0]) > box[0] and min(a[0], b[0]) < box[2]
                and max(a[1], b[1]) > box[1] and min(a[1], b[1]) < box[3]):
            lines[NO_WEIGHT if weight < 1e-6 else '#d9402f'].append(
                'M%.1f,%.1fL%.1f,%.1f' % (*to(a), *to(b)))
    for c, d in lines.items():
        if d:
            svg.items.append('<path d="%s" fill="none" stroke="%s" '
                             'stroke-width=".9"/>' % (''.join(d), c))
    for p in P.values() if isinstance(P, dict) else P:
        if p and box[0] < p[0] < box[2] and box[1] < p[1] < box[3]:
            svg.circle(*to(p), 2.6, fill='#d9402f')
    svg.items.append('</g>')
    # the box in the whole mesh, and lines from it to the enlargement
    (x0, y1), (x1, y0) = at(box[:2]), at(box[2:])
    for a, b in (((x1, y0), (X, Y)), ((x1, y1), (X, Y + H))):
        svg.line(*a, *b, color='#d9402f', width=1, dash='5 4')
        if whole[0] < 0:        # empty space beside the mesh: behind it
            svg.items.insert(0, svg.items.pop())
    for q in ((x0, y0, x1, y1), (X, Y, X + W, Y + H)):
        svg.polygon([(q[0], q[1]), (q[2], q[1]), (q[2], q[3]),
                     (q[0], q[3])], fill='none', stroke='#d9402f', width=1.6)
    low = 26 + max(h, H) + 24
    svg.h = low + 10
    svg.text(8, low, 'area of the cell, %s:' % unit, 12)
    for k, c in enumerate(BLUES):
        svg.rect(140 + 100 * k, low - 11, 14, 14, fill=c, stroke='#1f3b57')
        svg.text(159 + 100 * k, low, 'over %g' % areas[3] if k == 4 else
                 '%g to %g' % ((0, *areas)[k], areas[k]), 12)
    if lines[NO_WEIGHT]:
        svg.line(X + 160, low - 4, X + 185, low - 4, color=NO_WEIGHT,
                 width=2)
        svg.text(X + 191, low, 'edge of a triangle with zero weight', 12)
    svg.save(path)


def example1(d, exe, files):
    """San Francisco Bay: the start, A B C side by side, the steps of C."""
    m = {n: R.read_avs('%s/bay_%s.inp' % (d, n))[:3]
         for n in ('start', 'a', 'b', 'c1', 'c2', 'c')}
    # The window of refine_example_1_photo.jpg, which this script does not
    # make: longitude -122.52665 to -121.67304, latitude 37.43038 to
    # 38.16875, layer HLS_L30_Nadir_BRDF_Adjusted_Reflectance, 2021-10-15,
    # from gibs.earthdata.nasa.gov, with the outline drawn on it.
    box = (-2, -2, 73, 80.1)
    svg = Svg(900, 985)
    draw(svg, m['start'], box, 0, 0, 900, width=1.6)
    svg.save(HERE + '/refine_example_1_start.svg')

    svg = Svg(1000, 412)
    part = (3, 37.5, 16, 53)
    for k, (n, t) in enumerate((('a', 'A. refine only'),
                                ('b', 'B. smooth at the end'),
                                ('c', 'C. a bit at a time'))):
        draw(svg, m[n], part, 8 + 334 * k, 4, 316, t)
    svg.save(HERE + '/refine_example_1_compare.svg')

    svg = Svg(1000, 1130)
    for k, (n, t) in enumerate((('start', 'start'), ('c1', 'to 4 km'),
                                ('c2', 'to 2 km'), ('c', 'to 1 km'))):
        draw(svg, m[n], (-.5, -.5, 72, 79), 8 + 500 * (k % 2),
             4 + 566 * (k // 2), 484, t, .5 if k < 3 else .25)
    svg.save(HERE + '/refine_example_1_steps.svg')
    cells = read_cells(d + '/bay_cv_cells.vtu')
    voronoi(m['c'], cells, (.1, .2, .3, .4), (-.5, -.5, 72, 79),
            (8.6, 38.2, 15, 45.2), HERE + '/refine_example_1_voronoi.svg')
    print('example 1')
    area = [a for v, a, p in cells]
    print('  %d Voronoi cells, area %.4f to %.4f, sum %.4f'
          % (len(area), min(area), max(area), sum(area)))
    rows = {n: measure(m[n]) for n in ('start', 'a', 'b', 'c')}
    # the vertices that recon / 1 adds: the same deck without it
    e = run(exe, os.path.dirname(d) + '/without_recon1', 1, {
        **files, 'input.lgi': files['input.lgi'].replace(
            '\nrecon / 1\n', '\n')})
    rows['start']['added by recon / 1'] = 0
    for n in 'abc':
        rows[n]['added by recon / 1'] = rows[n]['vertices'] - measure(
            R.read_avs('%s/bay_%s.inp' % (e, n)))['vertices']
    for k in rows['a']:
        print('  %-24s' % k, *('%9.3f' % r[k] if isinstance(r[k], float)
                               else '%9d' % r[k] for r in rows.values()))


# the concentration: lower ends of the classes, and colors
CONC = ((90, '#bd0026'), (50, '#f03b20'), (10, '#fd8d3c'), (1, '#fed98e'),
        (-1, '#ffffff'))


def plume(x, y):
    """The concentration at (x, y), as conc.mlgi computes it."""
    a = (-.2588 * x - .9659 * y + 16.554) / 1.16
    b = (.9659 * x - .2588 * y - 8.619) / .22
    return 100 * math.exp(-min(50, a ** 4 + b ** 2))


def plume_error(mesh):
    """The largest difference between the concentration and its values
    at the vertices interpolated, at 7 points of each triangle."""
    worst = 0
    for t in mesh[1]:
        p = [mesh[0][i] for i in t]
        v = [plume(q[0], q[1]) for q in p]
        for w in ((1 / 3, 1 / 3, 1 / 3), (.6, .2, .2), (.2, .6, .2),
                  (.2, .2, .6), (.5, .5, 0), (0, .5, .5), (.5, 0, .5)):
            x, y = (sum(w[k] * p[k][j] for k in range(3)) for j in (0, 1))
            worst = max(worst, abs(plume(x, y) - sum(
                w[k] * v[k] for k in range(3))))
    return worst


def draw_field(svg, mesh, box, x, y, w, title='', width=.5):
    """Draw the triangles that touch box, colored by the concentration at
    their centers, and cut off at the edge of box."""
    P, T = mesh[:2]
    s = w / (box[2] - box[0])
    h = s * (box[3] - box[1])
    if title:
        svg.text(x, y + 14, title, 14, bold=True)
        y += 22
    path = {c: [] for v, c in CONC}
    for t in T:
        p = [P[i] for i in t]
        if (max(q[0] for q in p) > box[0] and min(q[0] for q in p) < box[2]
                and max(q[1] for q in p) > box[1]
                and min(q[1] for q in p) < box[3]):
            a = plume(sum(q[0] for q in p) / 3, sum(q[1] for q in p) / 3)
            path[next(c for v, c in CONC if a >= v)].append(
                'M' + 'L'.join('%.1f,%.1f' % (x + s * (q[0] - box[0]),
                                              y + h - s * (q[1] - box[1]))
                               for q in p) + 'Z')
    name = 'cut%d' % len(svg.items)
    svg.items.append('<clipPath id="%s"><rect x="%.1f" y="%.1f" width="%.1f" '
                     'height="%.1f"/></clipPath>' % (name, x, y, w, h))
    svg.items.append('<g clip-path="url(#%s)">' % name)
    for c, d in path.items():
        if d:
            svg.items.append('<path d="%s" fill="%s" stroke="#3b4a5a" '
                             'stroke-width="%.2f" stroke-linejoin="round"/>'
                             % (''.join(d), c, width))
    svg.items.append('</g>')


def example2(d, exe, files):
    """Cape Cod: the start, the three meshes, the Voronoi cells of C."""
    m = {n: R.read_avs('%s/plume_%s.inp' % (d, n))[:3]
         for n in ('start', 'a', 'b', 'c')}
    # Two images that this script does not make, with the outline and the
    # plume drawn on them. refine_example_2_photo.jpg: longitude -70.70 to
    # -69.8797, latitude 41.50 to 42.1115, layer Landsat_WELD_Corrected
    # Reflectance_TrueColor_Global_Annual, 2000-12-01, from
    # gibs.earthdata.nasa.gov. refine_example_2_plume.jpg: longitude
    # -70.5914 to -70.5070, latitude 41.6000 to 41.6630, USGSImageryOnly
    # from basemap.nationalmap.gov.
    whole, near = (0, 0, 68, 68), (9, 11.12, 16, 18.12)
    svg = Svg(900, 900)
    draw_field(svg, m['c'], whole, 0, 0, 900, width=.8)
    svg.save(HERE + '/refine_example_2_mesh.svg')
    svg = Svg(900, 900)
    draw_field(svg, m['start'], near, 0, 0, 900, width=1.4)
    svg.save(HERE + '/refine_example_2_start.svg')

    svg = Svg(1000, 505)
    for k, (n, t) in enumerate((('a', 'A. constant: over 1'),
                                ('b', 'B. junction: crosses 1'),
                                ('c', 'C. delta: changes by over 10'))):
        draw_field(svg, m[n], (11, 11.4, 14.2, 15.8), 8 + 334 * k, 4, 316, t)
    svg.text(8, 497, 'concentration:', 12)
    for k, (v, c) in enumerate(CONC[::-1]):
        svg.rect(110 + 88 * k, 486, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(129 + 88 * k, 497, ('under 1', '1 to 10', '10 to 50',
                                     '50 to 90', 'over 90')[k], 12)
    svg.save(HERE + '/refine_example_2_compare.svg')

    cells = read_cells(d + '/plume_cv_cells.vtu')
    voronoi(m['c'], cells, (.001, .01, .1, 1), whole, (11.4, 11.7, 12.9, 13.3),
            HERE + '/refine_example_2_voronoi.svg')
    print('example 2')
    # the same deck with plain smooth
    e = run(exe, os.path.dirname(d) + '/plain_smooth', 2, {
        **files, 'refine_conc.mlgi': files['refine_conc.mlgi'].replace(
            'smooth / position / esug / 1,0,0 / 0.5', 'smooth')})
    m.update({n + ' plain': R.read_avs('%s/plume_%s.inp' % (e, n))[:3]
              for n in 'abc'})
    for n, q in m.items():
        z = measure(q)
        print('  %-8s' % n, 'vertices %d, triangles %d, in the plume %d, '
              'shortest edge %.4f, worst error %.1f, smallest angle %.1f, '
              'under 20 degrees %d, not Delaunay %d, obtuse at the boundary '
              '%d' % (z['vertices'], z['triangles'], sum(
                  max(plume(*q[0][i][:2]) for i in t) > 1 for t in q[1]),
                  min(math.dist(q[0][t[k - 1]], q[0][t[k]]) for t in q[1]
                      for k in range(3)), plume_error(q),
                  z['smallest angle'], z['under 20 degrees'],
                  z['not Delaunay'], z['obtuse at the boundary']))


LAYERS = {1: '#f3d27a', 2: '#e3b98f', 3: '#c9c3b4'}
# the two wells: x, the surface, the top and bottom of the part that
# takes in water
WELLS = ((2900, 1511, 1400, 1230), (4500, 1512, 1330, 1130))


def draw_section(svg, mesh, box, x, y, w, title='', width=.5, angle=False):
    """Draw the part of the section in box, colored by layer or by the
    smallest angle, with the interfaces and the wells. Returns the height."""
    P, T, C = mesh
    s = w / (box[2] - box[0])
    h = s * (box[3] - box[1])
    if title:
        svg.text(x, y + 14, title, 14, bold=True)
        y += 22

    def at(p):
        return x + s * (p[0] - box[0]), y + h - s * (p[1] - box[1])
    path, side = {}, {}
    for t, c in zip(T, C):
        p = [P[i] for i in t]
        a = min(angles(p))
        color = LAYERS[int(c)] if not angle else (
            POOR if a < 20 else FAIR if a < 30 else GOOD)
        path.setdefault(color, []).append(
            'M' + 'L'.join('%.1f,%.1f' % at(q) for q in p) + 'Z')
        for k in range(3):
            side.setdefault(frozenset((t[k - 1], t[k])), []).append(c)
    name = 'cut%d' % len(svg.items)
    svg.items.append('<clipPath id="%s"><rect x="%.1f" y="%.1f" width="%.1f" '
                     'height="%.1f"/></clipPath>' % (name, x, y, w, h))
    svg.items.append('<g clip-path="url(#%s)">' % name)
    for c, q in path.items():
        svg.items.append('<path d="%s" fill="%s" stroke="#3b4a5a" '
                         'stroke-width="%.2f" stroke-linejoin="round"/>'
                         % (''.join(q), c, width))
    for e, c in side.items():
        if len(c) == 2 and c[0] != c[1]:
            svg.line(*(v for i in e for v in at(P[i])), color='#000',
                     width=3 * width)
    for wx, top, z1, z0 in WELLS:
        svg.line(*at((wx, top)), *at((wx, z1)), color='#0a7d3c', width=1.2)
        svg.line(*at((wx, z1)), *at((wx, z0)), color='#0a7d3c', width=3)
    svg.items.append('</g>')
    return h


def example3(d, exe, files):
    """The Albuquerque Basin: the section, A and B at a well, Voronoi."""
    m = {n: R.read_avs('%s/section_%s.inp' % (d, n))[:3]
         for n in ('start', 'a', 'b')}
    # refine_example_3_photo.jpg, which this script does not make:
    # longitude -106.7060 to -106.6291, latitude 35.0875 to 35.1125,
    # USGSImageryOnly from basemap.nationalmap.gov, with the line of the
    # section and the wells drawn on it.
    whole = (-10, -10, 7010, 1565)
    svg = Svg(1000, 262)
    draw_section(svg, m['b'], whole, 0, 0, 1000, width=.35)
    for k, (c, n) in enumerate(zip(LAYERS.values(), (
            'alluvium', 'upper Santa Fe Group', 'lower Santa Fe Group'))):
        svg.rect(8 + 170 * k, 240, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(28 + 170 * k, 252, n, 12)
    svg.save(HERE + '/refine_example_3_mesh.svg')
    svg = Svg(1000, 420)
    for k, (n, t) in enumerate((('a', 'A. exclusive'), ('b', 'B. inclusive'))):
        draw_section(svg, m[n], (2500, 1120, 3300, 1530), 8 + 500 * k, 4,
                     484, t, .6, angle=True)
    svg.h = 285
    svg.save(HERE + '/refine_example_3_compare.svg')
    cells = read_cells(d + '/section_cv_cells.vtu')
    voronoi(m['b'], cells, (200, 1000, 5000, 20000), whole,
            (2780, 1310, 3020, 1530), HERE + '/refine_example_3_voronoi.svg',
            'm2')
    print('example 3')
    for n, (P, T, C) in m.items():
        z = measure((P, T, C))
        a = {}
        for t, c in zip(T, C):
            p = [P[i] for i in t]
            a[c] = a.get(c, 0) + abs(
                (p[1][0] - p[0][0]) * (p[2][1] - p[0][1])
                - (p[1][1] - p[0][1]) * (p[2][0] - p[0][0])) / 2
        print('  %-6s' % n, z, {c: '%.1f' % v for c, v in a.items()})


def read_lines(text):
    """The lines in a UNG file: a list of lists of (x, y)."""
    out = []
    for a in (r.split() for r in text.split('\n')):
        if len(a) == 1 and a[0] != 'END':
            out.append([])
        elif len(a) == 2:
            out[-1].append((float(a[0]), float(a[1])))
    return out


# the width of a cell of the quadtree in km, and its color
WIDTHS = {40: '#ffffff', 20: '#e8f3ec', 10: '#bfe0cb', 5: '#74bd93',
          2.5: '#2f8f5f'}


def draw_quads(svg, mesh, lines, box, x, y, w, title='', width=.4):
    """Draw the cells of a quadtree that touch box, colored by width, and
    the rivers, cut off at the edge of box."""
    P, T = mesh[:2]
    s = w / (box[2] - box[0])
    h = s * (box[3] - box[1])
    if title:
        svg.text(x, y + 14, title, 14, bold=True)
        y += 22

    def at(p):
        return x + s * (p[0] - box[0]), y + h - s * (p[1] - box[1])
    path = {k: [] for k in WIDTHS}
    for t in T:
        X = [P[i][0] for i in t]
        Y = [P[i][1] for i in t]
        if (max(X) > box[0] and min(X) < box[2] and max(Y) > box[1]
                and min(Y) < box[3]):
            a, b = at((min(X), max(Y))), s * (max(X) - min(X))
            path[max(X) - min(X)].append('M%.2f,%.2fh%.2fv%.2fh-%.2fz'
                                         % (*a, b, b, b))
    name = 'cut%d' % len(svg.items)
    svg.items.append('<clipPath id="%s"><rect x="%.1f" y="%.1f" width="%.1f" '
                     'height="%.1f"/></clipPath>' % (name, x, y, w, h))
    svg.items.append('<g clip-path="url(#%s)">' % name)
    for k, d in path.items():
        if d:
            svg.items.append('<path d="%s" fill="%s" stroke="#3b4a5a" '
                             'stroke-width="%.2f"/>'
                             % (''.join(d), WIDTHS[k], width))
    for q, color in lines:
        svg.polyline([at(p) for p in q], color=color, width=3.5 * width)
    svg.items.append('</g>')
    svg.polygon([(x, y), (x + w, y), (x + w, y + h), (x, y + h)],
                fill='none', stroke='#3b4a5a', width=1)


def example4(d, exe, files):
    """The Rio Grande: the mesh beside the photo; the steps and a detail."""
    m = {n: R.read_avs('%s/quad_%s.inp' % (d, n))[:3]
         for n in ('start', 'trib', 'final')}
    trib = [(q, '#1f5fbf') for q in read_lines(files['trib.ung'])]
    rio = [(q, '#d9402f') for q in read_lines(files['rio.ung'])]
    # The box of refine_example_4_photo.jpg, which this script does not
    # make: longitude -109.3 to -102.7763, latitude 31.4 to 37.1557,
    # layer BlueMarble_ShadedRelief from gibs.earthdata.nasa.gov, with
    # the rivers drawn on it.
    box = (0, 0, 600, 640)
    svg = Svg(900, 960)
    draw_quads(svg, m['final'], trib + rio, box, .5, .5, 899, width=.7)
    svg.save(HERE + '/refine_example_4_mesh.svg')

    svg = Svg(1000, 1140)
    for k, (n, t, q, b) in enumerate((
            ('start', 'start: 40 km', trib + rio, box),
            ('trib', 'the Pecos and the Rio Chama to 5 km', trib, box),
            ('final', 'the Rio Grande to 2.5 km', trib + rio, box),
            ('final', 'the Rio Chama meets the Rio Grande', trib + rio,
             (230, 450, 350, 578)))):
        draw_quads(svg, m[n], q, b, 8 + 500 * (k % 2), 4 + 556 * (k // 2),
                   484, t, .4 if k < 3 else 1)
    svg.text(8, 1132, 'width of the cell:', 12)
    for k, (w, c) in enumerate(WIDTHS.items()):
        svg.rect(120 + 80 * k, 1121, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(139 + 80 * k, 1132, '%g km' % w, 12)
    svg.save(HERE + '/refine_example_4_steps.svg')
    tri = R.read_avs(d + '/tri.inp')[:3]
    cells = read_cells(d + '/tri_cv_cells.vtu')
    voronoi(tri, cells, (10, 40, 160, 640), box, (278, 494, 322, 541),
            HERE + '/refine_example_4_voronoi.svg')
    print('example 4')
    print('  triangles:', measure(tri))
    print('  %d Voronoi cells, area %.4f to %.4f, sum %.4f' % (
        len(cells), min(c[1] for c in cells), max(c[1] for c in cells),
        sum(c[1] for c in cells)))
    for n, (P, T, C) in m.items():
        w = [max(P[i][0] for i in t) - min(P[i][0] for i in t) for t in T]
        print('  %-6s %5d vertices %5d cells; by width:' % (
            n, len(P), len(T)), *('%g: %d' % (k, w.count(k))
                                  for k in WIDTHS), ' area %.1f' % sum(
                                      v * v for v in w))


def hull(q):
    """The corners of the convex polygon around the points q, in order."""
    q = sorted(set((round(a, 6), round(b, 6)) for a, b in q))
    if len(q) < 3:
        return []
    out = []
    for part in (q, q[::-1]):
        side = []
        for p in part:
            while len(side) > 1 and (
                    (side[-1][0] - side[-2][0]) * (p[1] - side[-2][1])
                    - (side[-1][1] - side[-2][1]) * (p[0] - side[-2][0])
                    <= 0):
                side.pop()
            side.append(p)
        out += side[:-1]
    return out


def cut(edges, y):
    """The polygon (x, z) where the plane of this y cuts a convex cell,
    given as pairs of points."""
    q = []
    for a, b in edges:
        if (a[1] - y) * (b[1] - y) < 0:
            u = (y - a[1]) / (b[1] - a[1])
            q.append((a[0] + u * (b[0] - a[0]), a[2] + u * (b[2] - a[2])))
    return hull(q)


def cut_mesh(mesh, y, color):
    """The cut of a mesh of tets or hexes: a list of (polygon, color);
    color is a function of the points of the cell and its material."""
    P, T, C = mesh
    out = []
    for t, c in zip(T, C):
        p = [P[i] for i in t]
        if min(q[1] for q in p) < y < max(q[1] for q in p):
            # every pair of vertices: the extra ones fall inside
            out.append((cut([(a, b) for i, a in enumerate(p)
                             for b in p[:i]], y), color(p, int(c))))
    return out


def cut_voronoi(path, y, areas):
    """The cut of the Voronoi cells (polyhedra) in ROOT_cells.vtu,
    colored by volume."""
    s = open(path).read()

    def array(name, kind):
        m = re.search(r'Name="%s"[^>]*>(.*?)</DataArray>' % name, s, re.S)
        return [kind(v) for v in m.group(1).split()]
    x = array('Points', float)
    P = [tuple(x[i:i + 3]) for i in range(0, len(x), 3)]
    conn, ends = array('face_connectivity', int), array('face_offsets', int)
    faces = [conn[a:b] for a, b in zip([0] + ends, ends)]
    pf = array('polyhedron_to_faces', int)
    ends = array('polyhedron_offsets', int)
    out = []
    for a, b, v in zip([0] + ends, ends, array('volume', float)):
        F = [faces[k] for k in pf[a:b]]
        z = [P[i][1] for q in F for i in q]
        if min(z) < y < max(z):
            out.append((cut([(P[q[k - 1]], P[q[k]]) for q in F
                             for k in range(len(q))], y),
                        BLUES[sum(v > u for u in areas)]))
    return out


def draw_cut(svg, polygons, box, x, y, w, title, width=.6):
    """Draw the cut of a mesh in box (x0, z0, x1, z1), w wide with its
    title at (x, y). Returns the function that puts a point on it."""
    s = w / (box[2] - box[0])
    h = s * (box[3] - box[1])
    svg.text(x, y + 14, title, 14, bold=True)
    y += 22

    def at(p):
        return x + s * (p[0] - box[0]), y + h - s * (p[1] - box[1])
    path = {}
    for p, c in polygons:
        if p:
            path.setdefault(c, []).append(
                'M' + 'L'.join('%.1f,%.1f' % at(q) for q in p) + 'Z')
    for c, d in path.items():
        svg.items.append('<path d="%s" fill="%s" stroke="#3b4a5a" '
                         'stroke-width="%.2f" stroke-linejoin="round"/>'
                         % (''.join(d), c, width))
    return at


def dot(a, b):
    return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]


def cross(a, b):
    return (a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2],
            a[0] * b[1] - a[1] * b[0])


def unit(a):
    n = math.sqrt(dot(a, a))
    return tuple(v / n for v in a)


def view(svg, faces, toward, size):
    """Draw faces, a list of (points, color) from back to front, as seen
    from the direction toward, in a square picture. Faces that look at the
    light are lighter."""
    d = unit(toward)
    right = unit(cross((0, 0, 1), d))
    up = cross(d, right)
    light = unit((.2, -.55, .8))
    q = [[(dot(p, right), dot(p, up)) for p in f] for f, c in faces]
    lo = [min(p[k] for f in q for p in f) for k in (0, 1)]
    hi = [max(p[k] for f in q for p in f) for k in (0, 1)]
    s = (size - 20) / max(hi[0] - lo[0], hi[1] - lo[1])
    dx = (size - s * (hi[0] - lo[0])) / 2
    dy = (size - s * (hi[1] - lo[1])) / 2
    for f, (p, c) in zip(q, faces):
        n = unit(cross([p[1][k] - p[0][k] for k in range(3)],
                       [p[2][k] - p[0][k] for k in range(3)]))
        g = .62 + .38 * abs(dot(n, light))
        rgb = '#%02x%02x%02x' % tuple(round(g * int(c[k:k + 2], 16))
                                      for k in (1, 3, 5))
        svg.items.append('<path d="M%sZ" fill="%s" stroke="#22303c" '
                         'stroke-width=".5" stroke-linejoin="round"/>' % (
                             'L'.join('%.1f,%.1f' % (
                                 dx + s * (a - lo[0]),
                                 size - dy - s * (b - lo[1]))
                                 for a, b in f), rgb))


CUBES = {1.0: '#ffffff', .5: '#bfe0cb', .25: '#2f8f5f'}


def fault_x(y, z, trace):
    """x of the fault at (y, z): the trace is at z = 2.4, and the fault
    goes .342 east for each .940 down."""
    for a, b in zip(trace, trace[1:]):
        if a[1] <= y <= b[1]:
            return (a[0] + (y - a[1]) / (b[1] - a[1]) * (b[0] - a[0])
                    + (2.4 - z) * .342 / .940)


def example5(d, exe, files):
    """The Pajarito fault: the octree cut at the fault, and sections."""
    # refine_example_5_photo.jpg, which this script does not make:
    # longitude -106.4300 to -106.2528, latitude 35.7800 to 35.9239,
    # USGSImageryOnly from basemap.nationalmap.gov, with the trace on it.
    m = {n: R.read_avs('%s/%s.inp' % (d, n))[:3]
         for n in ('octree_a', 'octree_b', 'tet')}
    trace = read_lines(files['trace.ung'])[0]
    # the cells that are not east of the fault, by their low corner
    P, T = m['octree_a'][:2]
    keep, small = [], {}
    for t in T:
        lo = [min(P[i][k] for i in t) for k in range(3)]
        w = max(P[i][0] for i in t) - lo[0]
        if lo[0] < fault_x(lo[1] + w / 2, lo[2] + w / 2, trace):
            keep.append((lo, w))
            n = round(w * 4)
            for i in range(n):
                for j in range(n):
                    for k in range(n):
                        small[tuple(round(4 * v) + e for v, e in zip(
                            lo, (i, j, k)))] = 1
    # from back to front as seen from the southeast and above: west to
    # east, north to south, bottom to top, level by level

    def order(cell):
        lo, w = cell
        c = [v + w / 2 for v in lo]
        out = []
        for size in (1, .5, .25):
            out += [math.floor(c[0] / size), -math.floor(c[1] / size),
                    math.floor(c[2] / size)]
        return out
    faces = []
    for lo, w in sorted(keep, key=order):
        x, y, z = lo
        n = round(w * 4)
        a, b, c = (round(4 * v) for v in lo)
        rg = range(n)
        if not all((a + n, b + i, c + j) in small for i in rg for j in rg):
            faces.append(([(x + w, y, z), (x + w, y + w, z),
                           (x + w, y + w, z + w), (x + w, y, z + w)],
                          CUBES[w]))
        if not all((a + i, b - 1, c + j) in small for i in rg for j in rg):
            faces.append(([(x, y, z), (x + w, y, z), (x + w, y, z + w),
                           (x, y, z + w)], CUBES[w]))
        if not all((a + i, b + j, c + n) in small for i in rg for j in rg):
            faces.append(([(x, y, z + w), (x + w, y, z + w),
                           (x + w, y + w, z + w), (x, y + w, z + w)],
                          CUBES[w]))
    svg = Svg(900, 900)
    view(svg, faces, (.75, -.55, .5), 900)
    svg.save(HERE + '/refine_example_5_view.svg')

    def by_width(p, c):
        return CUBES[round(max(q[0] for q in p) - min(q[0] for q in p), 2)]
    y = 8.1
    box = (0, -6, 16, 2)
    svg = Svg(1000, 580)
    start = [([(i, k), (i + 1, k), (i + 1, k + 1), (i, k + 1)], CUBES[1.0])
             for i in range(16) for k in range(-6, 2)]
    for n, (title, q) in enumerate((
            ('start: 1 km', start),
            ('A. in all directions', cut_mesh(m['octree_a'], y, by_width)),
            ('B. in x and y only', cut_mesh(m['octree_b'], y, by_width)),
            ('Voronoi cells of the vertices of A', cut_voronoi(
                d + '/tet_cv_cells.vtu', y, (.02, .05, .2, .6))))):
        at = draw_cut(svg, q, box, 8 + 500 * (n % 2), 4 + 280 * (n // 2),
                      484, title)
        a, b = at((fault_x(y, 2, trace), 2)), at((fault_x(y, -6, trace), -6))
        svg.line(*a, *b, color='#d9402f', width=2)
    svg.text(8, 574, 'width of the cell:', 12)
    for k, (w, c) in enumerate(CUBES.items()):
        svg.rect(120 + 80 * k, 563, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(139 + 80 * k, 574, '%g km' % w, 12)
    svg.text(508, 574, 'volume, km3:', 12)
    for k, (n, c) in enumerate(zip(('0 to .02', 'to .05', 'to .2', 'to .6',
                                    'over .6'), BLUES)):
        svg.rect(590 + 80 * k, 563, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(609 + 80 * k, 574, n, 12)
    svg.save(HERE + '/refine_example_5_section.svg')
    print('example 5')
    for n, (P, T, C) in m.items():
        print('  %-9s %6d vertices %6d cells' % (n, len(P), len(T)))


ROCK = {1: '#cfd3d6', 2: '#e8a33d', 3: '#b56a5a'}


def example6(d, exe, files):
    """Bingham Canyon: the mesh cut open, and sections."""
    # refine_example_6_photo.jpg, which this script does not make:
    # longitude -112.1840 to -112.1130, latitude 40.4960 to 40.5500,
    # USGSImageryOnly from basemap.nationalmap.gov, with two circles.
    m = {n: R.read_avs('%s/ore_%s.inp' % (d, n))[:3]
         for n in ('start', 'refined', 'final')}
    # the tets north of the section; their outer faces that look at us
    P, T, C = m['final']
    toward = unit((.35, -.8, .42))
    side = {}
    for t, c in zip(T, C):
        if sum(P[i][1] for i in t) / 4 > 2.8:
            for k in range(4):
                f = t[:k] + t[k + 1:]
                side.setdefault(frozenset(f), []).append((f, t[k], int(c)))
    faces = []
    for v in side.values():
        if len(v) == 1:
            f, inner, c = v[0]
            p = [P[i] for i in f]
            n = cross([p[1][k] - p[0][k] for k in range(3)],
                      [p[2][k] - p[0][k] for k in range(3)])
            if dot(n, [P[inner][k] - p[0][k] for k in range(3)]) > 0:
                n = tuple(-e for e in n)
            if dot(n, toward) > 0:
                faces.append((dot([sum(q[k] for q in p) / 3
                                   for k in range(3)], toward), p, ROCK[c]))
    svg = Svg(900, 900)
    view(svg, [(p, c) for z, p, c in sorted(faces, key=lambda f: f[0])],
         toward, 900)
    svg.save(HERE + '/refine_example_6_view.svg')
    y = 2.803
    svg = Svg(1000, 580)
    for n, (title, q) in enumerate((
            ('start: 0.5 km', cut_mesh(m['start'], y, lambda p, c: ROCK[c])),
            ('1. refined, one material', cut_mesh(
                m['refined'], y, lambda p, c: ROCK[c])),
            ('3. connected with three materials', cut_mesh(
                m['final'], y, lambda p, c: ROCK[c])),
            ('its control volumes', cut_voronoi(
                d + '/ore_cv_cells.vtu', y, (.002, .005, .015, .05))))):
        draw_cut(svg, q, (0, 0, 6, 3), 8 + 500 * (n % 2), 4 + 280 * (n // 2),
                 484, title)
    for k, (n, c) in enumerate(zip(('rock', 'ore', 'core'), ROCK.values())):
        svg.rect(8 + 80 * k, 563, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(27 + 80 * k, 574, n, 12)
    svg.text(508, 574, 'volume, km3:', 12)
    for k, (n, c) in enumerate(zip(('0 to .002', 'to .005', 'to .015',
                                    'to .05', 'over .05'), BLUES)):
        svg.rect(590 + 80 * k, 563, 14, 14, fill=c, stroke='#3b4a5a')
        svg.text(609 + 80 * k, 574, n, 12)
    svg.save(HERE + '/refine_example_6_section.svg')
    print('example 6')
    for n, (P, T, C) in m.items():
        v = {}
        for t, c in zip(T, C):
            a, b, e, g = (P[i] for i in t)
            v[c] = v.get(c, 0) + abs(dot(
                cross([b[k] - a[k] for k in range(3)],
                      [e[k] - a[k] for k in range(3)]),
                [g[k] - a[k] for k in range(3)])) / 6
        print('  %-8s %6d vertices %6d tets, volume by material' % (
            n, len(P), len(T)), {int(c): round(w, 4) for c, w in v.items()})


def main():
    exe = os.path.abspath(sys.argv[1])
    work = sys.argv[2] if len(sys.argv) > 2 else 'refine_examples_work'
    for n, files in decks().items():
        globals()['example%d' % n](run(exe, work, n, files), exe, files)


if __name__ == '__main__':
    main()
