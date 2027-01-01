"""make_cvor.py WORK: the decks and the models of test_conforming_voronoi.

MODELS   the outlines and surfaces, by name
DECKS    for each case its commands; what each must give is in
         check_cvor.py
"""
import math
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE] + [os.path.join(HERE, '..', d) for d in (
    'test_plc_check', 'test_condition')]
import cvorlib as V  # noqa: E402
from make_condition import EXAMPLE  # noqa: E402
from make_plc_check import fault  # noqa: E402

DIP = 50 * math.tan(math.radians(20))     # 20 degrees over 100 x 50
UTM = (443000.0, 3699000.0, 1700.0)


def sphere():
    """A ball of radius 1.5 in a box of side 6."""
    P, T = [], []
    V.block((-3, -3, -3), (3, 3, 3), 1, 0, P, T)
    V.ball((0, 0, 0), 1.5, 3, 2, 1, P, T)
    return P, T


def cube():
    """The unit cube."""
    P, T = [], []
    V.block((0, 0, 0), (1, 1, 1), 1, 0, P, T)
    return P, T


def column():
    """A column with eight sides, radius 2, 1.5 high."""
    P = [(2 * math.cos(k * math.pi / 4), 2 * math.sin(k * math.pi / 4), z)
         for z in (0.0, 1.5) for k in range(8)] + [(0., 0., 0.),
                                                   (0., 0., 1.5)]
    T = []
    for k in range(8):
        n = (k + 1) % 8
        T += [(k, n, n + 8), (k, n + 8, k + 8), (16, n, k),
              (17, k + 8, n + 8)]
    return P, [t + (0, 1) for t in T]


def sharp2():
    """A triangle with angles of 20, 90 and 70 degrees."""
    return [(0., 0.), (100., 0.), (100., 100 * math.tan(math.pi / 9))], [
        (0, 1, 0, 1), (1, 2, 0, 1), (2, 0, 0, 1)]


def needle():
    """A triangle with an angle of 0.1 degrees."""
    return [(0., 0.), (100., 0.),
            (100., 100 * math.tan(math.radians(0.1)))], [
        (0, 1, 0, 1), (1, 2, 0, 1), (2, 0, 0, 1)]


def sharp3():
    """The same as a wedge 3 long, 8 wide."""
    P = [(0.08 * x, y, 0.08 * z) for y in (0., 3.) for x, z in sharp2()[0]]
    return P, [t + (0, 1) for t in (
        (0, 1, 2), (3, 5, 4), (0, 4, 1), (0, 3, 4), (1, 5, 2), (1, 4, 5),
        (2, 3, 0), (2, 5, 3))]


def two_circles():
    """Two lenses 0.2 apart in a box."""
    P, S = V.box_with_circle(100., 50., 40., 25., 9.9, 180, 2)
    n = len(P)
    return P + V.circle(60., 25., 9.9, 180), \
        S + [(a + n, b + n, 1, 3) for a, b in V.rows(range(180))]


def faulted():
    """The fault and the block of test_plc_check."""
    P, T, A, B = fault()
    return P, [tuple(t) + (a, b) for t, a, b in zip(T, A, B)]


def open_box():
    """A square with one side missing."""
    P, S = V.layers2(1., 1., [])
    return P, S[1:]


def wrong():
    """the cube with outside and inside swapped on two triangles"""
    P, T = cube()
    return P, [t[:-2] + (1, 0) if i < 2 else t for i, t in enumerate(T)]


def crossed2():
    """Two rectangles of two materials that cross without a common vertex"""
    P, S = V.layers2(2., 1., [])
    return P + [(x + 1, y + .3) for x, y in P], \
        S + [(a + 4, b + 4, 2 * c, 2 * d) for a, b, c, d in S]


def crossed3():
    """two boxes that do"""
    P, T = [], []
    V.block((0, 0, 0), (2, 1, 1), 1, 0, P, T)
    V.block((1, .3, .3), (3, 1.3, 1.3), 2, 0, P, T)
    return P, T


def swapped(model):
    """the same facing the other way: itetclr0 and itetclr1 swapped"""
    P, T = model
    return P, [t[:-2] + (t[-1], t[-2]) for t in T]


def apart():
    """Two rectangles side by side, the second one inside out"""
    P, S = V.layers2(2., 1., [])
    return P + [(x + 3, y) for x, y in P], \
        S + [(a + 4, b + 4, 2 * d, 2 * c) for a, b, c, d in S]


def tilted():
    """a square that is not in a plane of constant z"""
    P, S = V.layers2(1., 1., [])
    return [(x, y, 0.3 * x) for x, y in P], S


MODELS = {
    'one': lambda: V.layers2(100., 50., []),
    'layers2': lambda: V.layers2(100., 50., [(20., 20.)]),
    'layers3': lambda: V.layers2(100., 50., [(15., 15.), (30., 30.)]),
    'dip': lambda: V.layers2(100., 50., [(25 - DIP, 25 + DIP)]),
    'lens': lambda: V.box_with_circle(100., 50., 50., 25., 10., 360, 2),
    'well': lambda: V.box_with_circle(100., 50., 50., 25., .5, 90, 0),
    'circles': two_circles,
    'open2': open_box, 'tilted': tilted,
    'cube': cube, 'wrong': wrong,
    'inside2': lambda: swapped(MODELS['layers2']()),
    'inside3': lambda: swapped(MODELS['slab']()),
    'apart': apart, 'crossed2': crossed2, 'crossed3': crossed3,
    'slab': lambda: V.slabs(8., 3., 4., [(1., 2.5)]),
    'slab3': lambda: V.slabs(8., 3., 4., [(1., 1.), (2., 3.)]),
    'fault': faulted,
    'sphere': sphere,
    'column': column, 'sharp2': sharp2, 'sharp3': sharp3,
    'needle': needle,
    'ring': lambda: V.ring(.5, 6., 2., 48, 8, 3),
    'open3': lambda: (cube()[0], cube()[1][1:]),
}
SHIFTED = {'slab_utm': 'slab', 'dip_utm': 'dip'}


def flat(model):
    """is it a 2D model?"""
    return len(MODELS[SHIFTED.get(model, model)]()[1][0]) == 4


def mesh(model, size, ghost, name=None, options='', check=True,
         again=False):
    """From a model to its .stor files, with the ghosts and without.
    again: the model was read before."""
    name = name or model
    two = flat(model)
    out = ['cmo / delete / mo_' + model] if again else []
    out += ['read / avs / %s.inp / mo_%s' % (model, model),
           'createpts / conforming_voronoi / mo / mo_%s / %s%s'
           % (model, size, options)]
    out += ['connect / noadd' if two else 'connect / exact / noadd',
            'dump / avs / %s_s.inp / mo' % name,
            'dump / control_volume / mo / stor, %s_f.stor' % name,
            'dump / control_volume / mo / stor, %s_r.stor / exclude, %d'
            % (name, ghost)]
    if check and not two:
        out.append('compute / cv_check / mo / mo_%s / exclude, %d'
                   % (model, ghost))
    return out


def plain():
    """The vertices of two ordinary meshes of the model dip: a grid, and
    the grid with its middle row moved onto the contact."""
    a, b = 25 - DIP, DIP / 50
    grid = [(5. * i, 5. * j) for j in range(11) for i in range(21)]
    return {'grid': grid,
            'moved': [(x, (a + b * x) * y / 25 if y <= 25 else
                       a + b * x + (50 - a - b * x) * (y - 25) / 25)
                      for x, y in grid]}


def connected(name):
    """such a mesh, from its vertices"""
    return ['read / avs / %s.inp / mo_p' % name,
            'cmo / create / mg / / / triplane', 'copypts / mg / mo_p',
            'cmo / select / mg', 'cmo / setatt / mg / imt / 1,0,0 / 1',
            'connect / noadd', 'dump / avs / %s_s.inp / mg' % name,
            'dump / control_volume / mg / stor, %s_f.stor' % name,
            'cmo / delete / mg', 'cmo / delete / mo_p']


POINT = ['cmo / create / mo_pt / / / tet',
         'createpts / xyz / 1,1,1 / %s / %s / 1,1,1',
         'hfield / create / hf / h_floor, %s / h_ceiling, %s / h_growth, 0.3',
         'hfield / add / hf / near, mo_pt / h_value, %s']


def point(p, low, high):
    """an hfield that is low at the point p and grows to high"""
    return [c % ((p, p) if c.startswith('createpts') else (low, high) if
                 'floor' in c else (low,)) if '%' in c else c for c in POINT]


# a command that must fail | how its message starts
E = 'ERROR createpts / conforming_voronoi: '
C = 'createpts / conforming_voronoi / '
ERRORS = (
    (C[:-3], E + 'mo_seeds and mo_plc are needed'),
    (C + 'mo', E + 'mo_seeds and mo_plc are needed'),
    (C + 'mo / mo_cube', E + 'give hfield, name or h_ceiling, size'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / hfield, hf',
     E + 'give hfield, name or h_ceiling'),
    (C + 'mo / mo_cube / h, 0.3', E + 'the largest size is h_ceiling'),
    (C + 'mo / mo_cube / h_ceiling, 0.', E + 'h_ceiling needs a size, over 0'),
    (C + 'mo / mo_cube / h_ceiling, small',
     E + 'h_ceiling needs a size, over 0'),
    (C + 'mo / mo_cube / hfield, 0.3', E + 'hfield needs a name'),
    (C + 'mo / mo_cube / hfield, nope', E + 'no hfield nope'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / imt_id_ghost, 0',
     E + 'imt_id_ghost needs a whole number, over 0'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / imt_id_ghost, 1',
     E + 'imt_id_ghost: 1 is a material of mo_cube'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / seed, 1.5',
     E + 'seed needs a whole'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / h_floor, 0.',
     E + 'h_floor needs a size, over 0'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / h_floor, 0.3',
     E + 'h_floor must be under h_ceiling'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / sharp_angle, 51',
     E + 'sharp_angle needs degrees'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / size, 2', E + 'not an option: size'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / cells_across, 4',
     E + 'cells_across needs h_ceiling and t_min'),
    (C + 'mo / mo_cube / hfield, hf / cells_across, 4 / t_min, 0.1',
     E + 'cells_across needs h_ceiling and t_min'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / cells_across, 0 / t_min, 0.1',
     E + 'cells_across needs a number, 1 or more'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / cells_across, 4 / t_min, 0.',
     E + 't_min needs a distance, over 0'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / cells_across, 4 / t_min, 2.',
     E + 't_min / cells_across is over h_ceiling'),
    (C + 'mo / mo_cube / h_ceiling, 0.3 / t_min, 0.1',
     E + 't_min is only for cells_across'),
    (C + 'mo / mo_cube / 0.3', E + 'a number where a keyword'),
    (C + 'mo / mo_none / h_ceiling, 0.3', E + 'no mesh object mo_none'),
    (C + 'mo_cube / mo_cube / h_ceiling, 0.3',
     E + 'mo_seeds and mo_plc need two'),
    (C + 'mo / mo_open3 / h_ceiling, 0.3',
     E + 'material 1 is not closed (3 open edges)'),
    (C + 'mo / mo_open2 / h_ceiling, 0.3',
     E + 'material 1 is not closed (2 open ends)'),
    (C + 'mo / mo_tilted / h_ceiling, 0.3',
     E + 'lines (2D) must all have the same z'),
    (C + 'mo / mo_plain / h_ceiling, 0.3', E + 'mo_plain has no itetclr0'),
    (C + 'mo / mo_pt / h_ceiling, 0.3', E + 'mo_pt has no triangles'),
    (C + 'mo / mo_apart / h_ceiling, 0.3',
     E + 'material 2 of mo_apart is inside'),
    (C + 'mo / mo_crossed2 / h_ceiling, 0.3',
     E + 'stopped: two parts of mo_crossed2'),
    (C + 'mo / mo_crossed3 / h_ceiling, 0.3',
     E + 'stopped: two parts of mo_crossed3'),
)

# The examples of the manual page (createpts_conforming_voronoi.md), word for
# word
LAYERS = """* a flat sheet of quads, 200 long and one strip (20) wide
cmo / create / s1 / / / quad
quadxy / 81,2 / 0. 0. 0. / 200. 0. 0. / 200. 20. 0. / 0. 20. 0. / 1,1,1
createpts / brick / xyz / 81,2,1 / 1,0,0 / connect
cmo / setatt / s1 / imt / 1,0,0 / 1
cmo / setatt / s1 / itetclr / 1,0,0 / 1
* ang = 2 pi x / 200, the angle for sin and cos
cmo / addatt / s1 / ang / vdouble / scalar / nnodes
math / multiply / s1 / ang / 1,0,0 / s1 / xic / 0.031415926536
* five copies: the bottom, the tops of units 1, 2 and 3, and the top
cmo / copy / s2 / s1
cmo / copy / s3 / s1
cmo / copy / s4 / s1
cmo / copy / s5 / s1
* s2: z = 20 + 7 sin(ang)
math / sin / s2 / zic / 1,0,0 / s2 / ang
math / multiply / s2 / zic / 1,0,0 / s2 / zic / 7.
math / add / s2 / zic / 1,0,0 / s2 / zic / 20.
* s3: z = 25 + 14 cos(ang)
math / cos / s3 / zic / 1,0,0 / s3 / ang
math / multiply / s3 / zic / 1,0,0 / s3 / zic / 14.
math / add / s3 / zic / 1,0,0 / s3 / zic / 25.
* s4: z = 39 - 13 sin(ang)
math / sin / s4 / zic / 1,0,0 / s4 / ang
math / multiply / s4 / zic / 1,0,0 / s4 / zic / -13.
math / add / s4 / zic / 1,0,0 / s4 / zic / 39.
cmo / setatt / s5 / zic / 1,0,0 / 80.
dump / avs / s1.inp / s1
dump / avs / s2.inp / s2
dump / avs / s3.inp / s3
dump / avs / s4.inp / s4
dump / avs / s5.inp / s5
* the units between them, a strip of hexes; 2 and 3 pinch out
cmo / create / mo_stack
stack / layers / avs / s1.inp,1 / s2.inp,2 / s3.inp,3 / s4.inp,4 / s5.inp,4 / pinch 0.
stack / fill / mo_hex / mo_stack
* the 2D section: the strip cut in the middle, with z as its y. The cut
* faces -y, so that the section faces +z (right-hand rule)
extract / plane / ptnorm / 0. 10. 0. / 0. -1. 0. / 1,0,0 / mo_quad / mo_hex
grid2grid / quadtotri2 / mo_tri / mo_quad
cmo / copyatt / mo_tri / mo_tri / yic / zic
cmo / setatt / mo_tri / zic / 1,0,0 / 0.
* nothing thinner than 5: the pinch-outs get blunt ends
condition / thin_units / mo_cond / mo_tri / t_min, 5.
* the lines, the vertices, the mesh, the FEHM files, and the cells
* for ParaView: layers_cells.vtu
extract / surfmesh / 1,0,0 / mo_plc / mo_cond
createpts / conforming_voronoi / mo_vor / mo_plc / h_ceiling, 8.
connect / noadd
dump / fehm / layers / mo_vor / exclude, 5 / paraview, layers
dump / avs / layers_vor.inp / mo_vor
"""

TUNNEL = """* the outline of the tunnel, 6 wide: arched roof, walls, floor
cmo / create / mo_tri / / / triplane
createpts / rtz / 1,19,1 / 3. 0. 0. / 3. 180. 0. / 1,1,1
trans / 1,0,0 / 0. 0. 0. / 30. 20. 0.
createpts / line / 7 / / / 27. 17. 0. / 27. 20. 0. / 1,1,1
createpts / line / 7 / / / 33. 17. 0. / 33. 20. 0. / 1,1,1
createpts / line / 13 / / / 27. 17. 0. / 33. 17. 0. / 1,1,1
filter / 1,0,0
rmpoint / compress
pset / tunnel / seq / 1,0,0
* the outside of its lining, 0.5 thick
cmo / create / mo_out / / / triplane
createpts / rtz / 1,19,1 / 3.5 0. 0. / 3.5 180. 0. / 1,1,1
trans / 1,0,0 / 0. 0. 0. / 30. 20. 0.
createpts / line / 8 / / / 26.5 16.5 0. / 26.5 20. 0. / 1,1,1
createpts / line / 8 / / / 33.5 16.5 0. / 33.5 20. 0. / 1,1,1
createpts / line / 15 / / / 26.5 16.5 0. / 33.5 16.5 0. / 1,1,1
copypts / mo_tri / mo_out
cmo / select / mo_tri
filter / 1,0,0
rmpoint / compress
pset / lined / seq / 1,0,0
* the contact between the two rocks, and the corners of the section
createpts / line / 11 / / / 38. 0. 0. / 68. 50. 0. / 1,1,1
createpts / xyz / 2,2,1 / 0. 0. 0. / 100. 50. 0. / 1,1,1
cmo / setatt / mo_tri / imt / 1,0,0 / 1
connect / noadd
* rock 1 left of the contact, rock 2 right of it, 3 the lining
surface / contact / intrface / plane / 38. 0. 0. / 68. 50. 0. / 38. 0. 1.
region / right / ge contact
pset / right / region / right / 1,0,0
eltset / right / exclusive / pset, get, right
eltset / lined / exclusive / pset, get, lined
eltset / tunnel / exclusive / pset, get, tunnel
cmo / setatt / mo_tri / itetclr / 1,0,0 / 1
cmo / setatt / mo_tri / itetclr / eltset, get, right / 2
cmo / setatt / mo_tri / itetclr / eltset, get, lined / 3
* the tunnel is a hole
rmpoint / element / eltset, get, tunnel
rmpoint / compress
resetpts / itp
* the lines, the vertices, the mesh, the FEHM files, and the cells
* for ParaView: tunnel_cells.vtu
extract / surfmesh / 1,0,0 / mo_plc / mo_tri
createpts / conforming_voronoi / mo_vor / mo_plc / h_ceiling, 5.
connect / noadd
dump / fehm / tunnel / mo_vor / exclude, 4 / paraview, tunnel
dump / avs / tunnel_vor.inp / mo_vor
"""

PINCH = """* flat sheets of triangles, 8 x 4: the bottom, the base of unit 2, its top,
* and the top
cmo / create / q1 / / / quad
quadxy / 17,9 / 0. 0. 0. / 8. 0. 0. / 8. 4. 0. / 0. 4. 0. / 1,1,1
createpts / brick / xyz / 17,9,1 / 1,0,0 / connect
grid2grid / quadtotri2 / s1 / q1
cmo / setatt / s1 / imt / 1,0,0 / 1
cmo / setatt / s1 / itetclr / 1,0,0 / 1
cmo / copy / s2 / s1
cmo / setatt / s2 / zic / 1,0,0 / 1.
* s3 slopes: z = 0.6 + 0.12 x + 0.1 y, under s2 at one side
* (its yic is 0.1 y for a moment, and then y again)
cmo / copy / s3 / s1
math / multiply / s3 / zic / 1,0,0 / s3 / xic / 0.12
math / multiply / s3 / yic / 1,0,0 / s3 / yic / 0.1
math / add / s3 / zic / 1,0,0 / s3 / zic / s3 / yic
math / add / s3 / zic / 1,0,0 / s3 / zic / 0.6
math / multiply / s3 / yic / 1,0,0 / s3 / yic / 10.
cmo / copy / s4 / s1
cmo / setatt / s4 / zic / 1,0,0 / 3.
dump / avs / s1.inp / s1
dump / avs / s2.inp / s2
dump / avs / s3.inp / s3
dump / avs / s4.inp / s4
* three units between them; unit 2 pinches out
cmo / create / mo_stack
stack / layers / avs / s1.inp,1 / s2.inp,2 / s3.inp,3 / s4.inp,3 / pinch 0.
stack / fill / mo_pri / mo_stack
hextotet / 3 / mo_tet / mo_pri
filter / 1,0,0
rmpoint / zero_volume / 1.e-10
rmpoint / compress
resetpts / itp
* unit 2 ends in a wall: nothing thinner than 0.25
condition / thin_units / mo_cond / mo_tet / t_min, 0.25
* the surfaces of the model
extract / surfmesh / 1,0,0 / mo_plc / mo_cond
compute / plc_check / mo_plc / t_min, 0.25
* the vertices of the Voronoi cells, and the mesh
createpts / conforming_voronoi / mo_vor / mo_plc / h_ceiling, 0.5
connect / exact / noadd
* do the cells follow the surfaces?
compute / cv_check / mo_vor / mo_plc / exclude, 4
* the FEHM files, without the ghosts, and the cells for ParaView: pinch_cells.vtu
dump / fehm / pinch / mo_vor / exclude, 4 / paraview, pinch
dump / avs / pinch_vor.inp / mo_vor
"""

DECKS = {
    'cv01_one': mesh('one', 'h_ceiling, 5.', 2),
    'cv02_layers2': mesh('layers2', 'h_ceiling, 5.', 3),
    'cv03_layers3': mesh('layers3', 'h_ceiling, 5.', 4),
    'cv04_dip': mesh('dip', 'h_ceiling, 5.', 3) + connected('grid') +
    connected('moved') +
    mesh('dip_utm', 'h_ceiling, 5.', 3),
    'cv05_lens': mesh('lens', 'h_ceiling, 5.', 3, 'lens_1') +
    mesh('lens', 'h_ceiling, 2.5', 3, 'lens_2', again=True) +
    mesh('lens', 'h_ceiling, 1.25', 3, 'lens_4', again=True),
    'cv06_well': mesh('well', 'h_ceiling, 5.', 2, 'well_1') +
    mesh('well', 'h_ceiling, 2.5', 2, 'well_2', again=True) +
    mesh('well', 'h_ceiling, 1.25', 2, 'well_4', again=True),
    'cv07_hfield': point('30. 20. 0.', '0.3', '6.') +
    mesh('one', 'hfield, hf', 2, 'near2') +
    ['hfield / delete / hf', 'cmo / delete / mo_pt'] +
    point('0.3 0.4 0.5', '0.03', '0.3') +
    mesh('cube', 'hfield, hf', 2, 'near3'),
    'cv08_circles': mesh('circles', 'h_ceiling, 5.', 4),
    'cv09_layers': LAYERS.strip().split('\n'),
    'cv10_tunnel': TUNNEL.strip().split('\n'),
    'cv11_cube': mesh('cube', 'h_ceiling, 0.2', 2),
    'cv12_dip3': mesh('slab', 'h_ceiling, 0.6', 3) +
    mesh('slab_utm', 'h_ceiling, 0.6', 3),
    'cv13_layers3': mesh('slab3', 'h_ceiling, 0.6', 4),
    'cv14_fault': mesh('fault', 'h_ceiling, 0.4', 9,
                       options=' / imt_id_ghost, 9'),
    'cv15_sphere': mesh('sphere', 'h_ceiling, 0.6', 3, 'sphere_1') +
    mesh('sphere', 'h_ceiling, 0.4', 3, 'sphere_2', again=True),
    'cv16_ring': mesh('ring', 'h_ceiling, 0.6', 2),
    'cv21_column': mesh('column', 'h_ceiling, 0.6', 2,
                        options=' / sharp_angle, 50') +
    mesh('column', 'h_ceiling, 0.6', 2, 'edges', again=True),
    'cv23_turned': mesh('inside2', 'h_ceiling, 5.', 3) +
    mesh('inside3', 'h_ceiling, 0.6', 3, check=False),
    'cv26_needle': mesh('needle', 'h_ceiling, 5.', 2),
    'cv22_sharp': mesh('sharp2', 'h_ceiling, 5.', 2) +
    mesh('sharp3', 'h_ceiling, 0.6', 2),
    'cv17_pinch': EXAMPLE.strip().split('\n') + [
        'extract / surfmesh / 1,0,0 / mo_plc0 / mo_tet',
        C + 'mo_v0 / mo_plc0 / h_ceiling, 0.5',
        C + 'mo_v / mo_plc / h_ceiling, 0.5',
        'connect / exact / noadd',
        'compute / cv_check / mo_v / mo_plc / exclude, 4',
        'dump / fehm / wedge / mo_v / exclude, 4'],
    'cv20_pinch_out': PINCH.strip().split('\n'),
    # two examples again, with the size from the thickness of the units
    'cv24_across2': LAYERS.split('createpts / conf')[0].split('\n')[:-2] + [
        'extract / surfmesh / 1,0,0 / mo_plc / mo_cond',
        C + 'mo_v / mo_plc / h_ceiling, 20. / cells_across, 4 / t_min, 5.',
        'cmo / list', 'connect / noadd', 'dump / avs / across2_s.inp / mo_v'],
    'cv25_across3': PINCH.split('* the vertices of')[0].strip().split('\n') + [
        C + 'mo_v / mo_plc / t_min, 0.25 / cells_across, 4. / h_ceiling, 1.',
        'cmo / list', 'connect / exact / noadd',
        'compute / cv_check / mo_v / mo_plc / exclude, 4',
        'dump / avs / across3_s.inp / mo_v',
        # corners only: no ball at any vertex
        'read / avs / slab.inp / mo_slab',
        C + 'mo_v / mo_slab / t_min, 0.25 / cells_across, 4 / h_ceiling, 1.'],
    'cv18_repeat': ['read / avs / slab.inp / mo_slab'] + [
        x for n, s in (('a', 1), ('b', 1), ('c', 2)) for x in (
            C + 'm%s / mo_slab / h_ceiling, 0.6 / seed, %d' % (n, s),
            'dump / avs / same_%s.inp / m%s' % (n, n))],
    'cv19_errors': [
        'read / avs / %s.inp / mo_%s' % (n, n)
        for n in ('cube', 'open2', 'open3', 'tilted', 'wrong', 'apart', 'crossed2',
                  'crossed3')] + [
        'cmo / create / mo_plain / / / quad',
        'quadxy / 3,3 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0. / 1,1,1',
        'createpts / brick / xyz / 3,3,1 / 1,0,0 / connect',
        'grid2grid / quadtotri2 / mo_tri / mo_plain',
        'cmo / delete / mo_plain', 'cmo / copy / mo_plain / mo_tri'] +
    point('0. 0. 0.', '0.1', '0.3') + [c for c, _ in ERRORS] +
    [C + 'mo / mo_wrong / h_ceiling, 0.3'] +
    mesh('cube', 'h_ceiling, 0.3', 2, 'last', again=True),
}


def main(work):
    """Write everything into the folder work."""
    for name, make in MODELS.items():
        P, C = make()
        if name in ('layers3', 'slab3'):
            # every third cell the other way round: the same model
            C = [(c[1], c[0]) + tuple(c[2:-2]) + (c[-1], c[-2]) if i % 3 == 0
                 else c for i, c in enumerate(C)]
        V.write_avs(os.path.join(work, name + '.inp'), P, C)
    for name, model in SHIFTED.items():
        V.write_avs(os.path.join(work, name + '.inp'), *MODELS[model](),
                    UTM)
    for name, P in plain().items():
        V.write_avs(os.path.join(work, name + '.inp'), P, [])
    for name, deck in DECKS.items():
        with open(os.path.join(work, name + '.lgi'), 'w') as f:
            f.write('\n'.join(deck + ['finish', '']))
    print('%d decks, %d models' % (len(DECKS), len(MODELS) + len(SHIFTED)))


if __name__ == '__main__':
    main(sys.argv[1])
