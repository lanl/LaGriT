"""make_condition.py WORK: the decks and the meshes of test_condition.

MODELS   the meshes, by name (tets; those of co19 and co20: triangles)
DECKS    for each case its commands. "condition" lines go to LaGriT as they
         are; what each must give is in check_condition.py.
"""
import math
import os
import random
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import condlib as C  # noqa: E402

T_MIN = 0.265       # the wedges are cut near the middle of a grid cell
XS, YS = C.lines(0, 8, 16), C.lines(0, 2, 4)
UTM = (498000.0, 3967000.0, 1800.0)


def flat(z):
    """the surface at height z"""
    return lambda x, y: z


def wedge(move=None, units=(1, 2, 3)):
    """A layer from 0 thick (x = 0) to 0.8 (x = 8), its lower side flat."""
    return C.layers(XS, YS, (flat(0), flat(1), lambda x, y: 1 + 0.1 * x,
                             flat(3)), units, move)


def stack():
    """Two layers on each other, 0.1 x and 0.082 x thick."""
    return C.layers(XS, YS, (flat(0), flat(1), lambda x, y: 1 + 0.1 * x,
                             lambda x, y: 1 + 0.182 * x, flat(4)),
                    (1, 2, 3, 4))


def quarter(share):
    """A layer 0.2 thick; above it unit 4 from x = 0 to 8 share, then 3."""
    return C.layers(C.lines(0, 8, 20), YS,
                    (flat(0), flat(1), flat(1.2), flat(3)),
                    (1, 2, lambda x, y: 4 if x < 8 * share else 3))


def blocks():
    """Unit 1 with two blocks of unit 5 in it, 0.5 x 0.5 x 0.5 and
    1 x 0.5 x 0.5."""
    def mid(x, y):
        """the unit in the middle layer"""
        inside = 0.5 < y < 1
        return 5 if inside and (1 < x < 1.5 or 4 < x < 5) else 1
    return C.layers(XS, YS, (flat(0), flat(1), flat(1.5), flat(3)),
                    (1, mid, 1))


def blocks2():
    """the section through these: 0.5 x 0.5 and 1 x 0.5"""
    def mid(x, y):
        """the unit in the middle layer"""
        return 5 if 1 < x < 1.5 or 4 < x < 5 else 1
    return C.layers2(XS, (flat(0), flat(1), flat(1.5), flat(3)),
                     (1, mid, 1))


def crossed():
    """Two layers on each other that thin out in x and in y."""
    g = C.lines(0, 8, 16)
    return C.layers(g, g, (flat(0), flat(1), lambda x, y: 1 + 0.1 * x,
                           lambda x, y: 1 + 0.1 * x + 0.1 * y, flat(4)),
                    (1, 2, 3, 4))


def carried():
    """A wedge with a layer on it that is 0.2 thick everywhere."""
    return C.layers(XS, YS, (flat(0), flat(1), lambda x, y: 1 + 0.1 * x,
                             lambda x, y: 1.2 + 0.1 * x, flat(4)),
                    (1, 2, 3, 4))


def hills():
    """Six units in folds, up to 25 degrees steep. Four of them thin out in
    different directions, or thin down in the middle and thicken again.
    Unit 3 is two layers of tets, so it has vertices inside."""
    thick = (lambda x, y: 1.5,
             lambda x, y: max(0.0, 0.16 * (x - 1.3) + 0.04 * y),
             lambda x, y: 0.22 + 0.10 * abs(y - 3.1) + 0.02 * x,
             lambda x, y: 0.22 + 0.10 * abs(y - 3.1),
             lambda x, y: max(0.0, 0.15 * (6.2 - y) - 0.05 * x),
             lambda x, y: 0.3 + 0.28 * math.sin(0.9 * x + 0.5 * y),
             lambda x, y: 1.6 + 0.1 * x)

    def top(n):
        """the surface on top of the first n layers"""
        return lambda x, y: sum(t(x, y) for t in thick[:n])

    def fold(p):
        """up and down, so volumes stay"""
        return p[0], p[1], p[2] + 0.4 * math.sin(p[0]) + 0.1 * p[1]
    return C.layers(C.lines(0, 9, 22), C.lines(0, 7, 17),
                    [top(n) for n in range(8)], (1, 2, 3, 3, 5, 6, 8), fold)


# the surfaces of "waves": four units, 200 long. Where a surface is under the
# one below it, it lies on that one: units 2 and 3 pinch out, four times in
# all. Unit 1 has a flat lower side and an upper one that slopes
WAVES = (lambda x: 0.0,
         lambda x: 20 + 7 * math.sin(math.pi * x / 100),
         lambda x: 25 + 14 * math.cos(math.pi * x / 100),
         lambda x: 39 - 13 * math.sin(math.pi * x / 100),
         lambda x: 80.0)
WAVE_WIDTH = 160.0


def wave(k):
    """the height of surface k, not under those below it"""
    return lambda x, y: max(s(x) for s in WAVES[:k + 1])


def flipped(model):
    """the same with half of its triangles clockwise"""
    X, T, U = model
    return X, [(t[0], t[2], t[1]) if i % 2 else t
               for i, t in enumerate(T)], U


def wedge2(move=None):
    """the section through the wedge"""
    return C.layers2(XS, (flat(0), flat(1), lambda x, y: 1 + 0.1 * x,
                          flat(3)), (1, 2, 3), move)


def down2():
    """the section through the wedge, facing -z (right-hand rule)"""
    X, T, U = wedge2()
    return X, [(t[0], t[2], t[1]) for t in T], U


def turn2(p):
    """30 degrees in the plane, and at UTM coordinates"""
    c, s = math.cos(math.pi / 6), math.sin(math.pi / 6)
    return (c * p[0] - s * p[1] + UTM[0], s * p[0] + c * p[1] + UTM[1],
            UTM[2])


# a wedge whose edge runs obliquely over the grid, on unit 1; on it a sheet,
# unit 3, that is too thin everywhere; for x + y > 6 a sheet of nearly no
# thickness between them, unit 4 (elsewhere that is unit 2 as well)
SHEET, HAIR = 0.15, 0.00003


def oblique(x, y):
    """the thickness of the wedge (unit 2)"""
    return 0.1 + 0.07 * x + 0.045 * y


def sheets(move=None):
    """these units, each cell 24 tets"""
    g = C.lines(0, 8, 16)
    X, T, U = C.layers24(
        g, g, (flat(0), flat(1), lambda x, y: 1 + oblique(x, y),
               lambda x, y: 1 + oblique(x, y) + HAIR,
               lambda x, y: 1 + oblique(x, y) + HAIR + SHEET),
        (1, 2, lambda x, y: 4 if x + y > 6 else 2, 3))
    return [move(p) for p in X] if move else X, T, U


def wedge4():
    """the section through the wedge, each cell four triangles"""
    return C.layers2(XS, (flat(0), flat(1), lambda x, y: 1 + 0.1 * x,
                          flat(3)), (1, 2, 3), middle=True)


def last_digit(seed):
    """The hills, the last digit of the coordinates one up, one down or as
    it is: as another computer may give them."""
    r = random.Random(seed)
    X, T, U = hills()
    return ([tuple(v * (1 + r.choice((-1, 0, 1)) * 2.3e-16) for v in p)
             for p in X], T, U)


def two():
    """Two wedges, one on the other, that thin out in different directions:
    their cuts come close to each other. Each cell 24 tets."""
    g = C.lines(0, 8, 16)

    def a(x, y):
        return 0.07 + 0.063 * x + 0.076 * y

    def b(x, y):
        return 0.043 + 0.109 * (8 - x) + 0.096 * y

    return C.layers24(
        g, g, (flat(0), flat(1), lambda x, y: 1 + a(x, y),
               lambda x, y: 1 + a(x, y) + b(x, y), flat(3.5)), (1, 2, 3, 4))


MODELS = {
    'two': two,
    'sheets': sheets,
    'turned': lambda: sheets(C.turn(35, 50, UTM)),
    'wedge4': wedge4,
    'waves': lambda: C.layers(
        C.lines(0, 200, 80), C.lines(0, WAVE_WIDTH, 4),
        [wave(k) for k in range(5)], (1, 2, 3, 4)),
    'waves2': lambda: C.layers2(
        C.lines(0, 200, 80), [wave(k) for k in range(5)], (1, 2, 3, 4)),
    'wedge2': wedge2,
    'turned2': lambda: flipped(wedge2(turn2)),
    'down2': down2,
    'carried': carried,
    'hills': hills,
    'last1': lambda: last_digit(1),
    'last2': lambda: last_digit(2),
    'last3': lambda: last_digit(3),
    'wedge': wedge,
    'even': lambda: C.layers(XS, YS, (flat(0), flat(1), flat(1.2), flat(3)),
                             (1, 2, 3)),
    'stack': stack,
    'tilted': lambda: wedge(C.turn(30, 40)),
    'utm': lambda: wedge(C.turn(30, 40, UTM)),
    'under40': lambda: quarter(0.4),
    'under60': lambda: quarter(0.6),
    'blocks': blocks,
    'blocks2': blocks2,
    'crossed': crossed,
    'numbers': lambda: wedge(units=(7, 40, 3)),
}

READ = 'read / avs / %s.inp / mo_%s'
COND = 'condition / thin_units / mo_%s / mo_%s / t_min, %s'
DUMP = 'dump / avs / %s.inp / mo_%s'


def one(case, model, options='', t_min=T_MIN, name='out'):
    """read a model, condition it, write the result"""
    return [READ % (model, model),
            (COND % (name, model, t_min)) + options,
            DUMP % (case + '_' + name, name)]


def again(case, model, options, name, t_min=T_MIN):
    """another run on a model that is there already"""
    return one(case, model, options, t_min, name)[1:]


# a command that must fail | the start of its message
ERRORS = (
    ('condition', 'ERROR condition: the second word must be thin_units'),
    ('condition / thick_units / mo_out / mo_wedge / t_min, 0.2',
     'ERROR condition: the second word must be thin_units'),
    ('condition / thin_units / mo_out',
     'ERROR condition / thin_units: mo_out and mo_in are needed'),
    ('condition / thin_units / mo_out / 0.2',
     'ERROR condition / thin_units: mo_out and mo_in are needed'),
    ('condition / thin_units / mo_out / mo_wedge',
     'ERROR condition / thin_units: t_min, distance is needed'),
    ('condition / thin_units / mo_out / mo_wedge / over, 1.6',
     'ERROR condition / thin_units: t_min, distance is needed'),
    ('condition / thin_units / mo_out / mo_wedge / t_min',
     'ERROR condition / thin_units: t_min needs a distance, over 0'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, -1.',
     'ERROR condition / thin_units: t_min needs a distance, over 0'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, small',
     'ERROR condition / thin_units: t_min needs a distance, over 0'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, 0.2 / over, 0.9',
     'ERROR condition / thin_units: over needs a number from 1 to 3'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, 0.2 / over, 4',
     'ERROR condition / thin_units: over needs a number from 1 to 3'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, 0.2 / prefer',
     'ERROR condition / thin_units: prefer needs one or more units'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, 0.2 / prefer, 1.5',
     'ERROR condition / thin_units: prefer needs one or more units'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, 0.2 / prefer,1,3,1',
     'ERROR condition / thin_units: prefer: unit 1 is there twice'),
    ('condition / thin_units / mo_out / mo_wedge / t_min, 0.2 / under, 2',
     'ERROR condition / thin_units: not an option: under'),
    ('condition / thin_units / mo_out / mo_wedge / 0.2',
     'ERROR condition / thin_units: a number where a keyword should be'),
    ('condition / thin_units / mo_out / mo_none / t_min, 0.2',
     'ERROR condition / thin_units: no mesh object mo_none'),
    ('condition / thin_units / mo_wedge / mo_wedge / t_min, 0.2',
     'ERROR condition / thin_units: mo_out and mo_in need two names'),
    ('condition / thin_units / mo_out / mo_hex / t_min, 0.2',
     'ERROR condition / thin_units: mo_hex must be tets only'),
    ('condition / thin_units / mo_out / mo_pts / t_min, 0.2',
     'ERROR condition / thin_units: mo_pts has no tets or triangles'),
    ('condition / thin_units / mo_out / mo_quad / t_min, 0.2',
     'ERROR condition / thin_units: mo_quad must be tets only, or tri'),
    ('condition / thin_units / mo_out / mo_slope / t_min, 0.2',
     'ERROR condition / thin_units: mo_slope: triangles must all have'),
    ('condition / thin_units / mo_out / mo_zero / t_min, 0.2',
     'ERROR condition / thin_units: mo_zero: itetclr must be over 0'),
    ('condition / thin_units / mo_out / mo_flip / t_min, 0.2',
     'ERROR condition / thin_units: mo_flip: 4 tets are inside out'),
)

SETUP_ERRORS = [
    'cmo / create / mo_quad / / / quad',
    'quadxy / 3,3 / 0. 0. 0. / 1. 0. 0. / 1. 1. 0. / 0. 1. 0. / 1,1,1',
    'createpts / brick / xyz / 3,3,1 / 1,0,0 / connect',
    READ % ('wedge2', 'slope'),
    'cmo / setatt / mo_slope / zic / 7,7,1 / 0.1',
    'cmo / create / mo_hex / / / hex',
    'createpts / brick / xyz / 3,3,3 / 0. 0. 0. / 1. 1. 1. / 1,1,1',
    'cmo / create / mo_pts / / / tet',
    'createpts / xyz / 2,2,2 / 0. 0. 0. / 1. 1. 1. / 1,1,1',
    'read / avs / wedge.inp / mo_zero',
    'cmo / setatt / mo_zero / itetclr / 5,9,1 / 0',
    'read / avs / flipped.inp / mo_flip',
    READ % ('wedge', 'wedge'),
]

# the example of the manual page CONDITION.md (its figure is made from what
# this deck writes: docs/pages/docs/commands/figures/make_condition_figure.py)
EXAMPLE = """* four flat sheets of quads, 8 x 2; two of them made to slope
cmo / create / s1 / / / quad
quadxy / 17,5 / 0. 0. 0. / 8. 0. 0. / 8. 2. 0. / 0. 2. 0. / 1,1,1
createpts / brick / xyz / 17,5,1 / 1,0,0 / connect
cmo / setatt / s1 / imt / 1,0,0 / 1
cmo / setatt / s1 / itetclr / 1,0,0 / 1
cmo / copy / s2 / s1
cmo / setatt / s2 / zic / 1,0,0 / 1.
cmo / copy / s3 / s1
math / multiply / s3 / zic / 1,0,0 / s3 / xic / 0.1
math / add / s3 / zic / 1,0,0 / s3 / zic / 1.05
cmo / copy / s4 / s1
cmo / setatt / s4 / zic / 1,0,0 / 3.
dump / avs / s1.inp / s1
dump / avs / s2.inp / s2
dump / avs / s3.inp / s3
dump / avs / s4.inp / s4
* three units between them; the middle one is 0.05 to 0.85 thick
cmo / create / mo_stack
stack / layers / avs / s1.inp,1 / s2.inp,2 / s3.inp,3 / s4.inp,3
stack / fill / mo_hex / mo_stack
hextotet / 24 / mo_tet / mo_hex
* nothing thinner than 0.265
condition / thin_units / mo_out / mo_tet / t_min, 0.265
* is it fit to mesh now?
extract / surfmesh / 1,0,0 / mo_plc / mo_out
compute / plc_check / mo_plc / t_min, 0.265
dump / avs / co16_tet.inp / mo_tet
dump / avs / co16_out.inp / mo_out
"""

# a layer that pinches out in a stack of sheets: unit 2 would be 0.12 x - 0.23
# thick, so it ends between x = 1.5 and 2. The stack without a pinch distance,
# and with one; the second figure of the manual page is made from it
SHEETS = """cmo / create / q1 / / / quad
quadxy / 17,5 / 0. 0. 0. / 8. 0. 0. / 8. 2. 0. / 0. 2. 0. / 1,1,1
createpts / brick / xyz / 17,5,1 / 1,0,0 / connect
grid2grid / quadtotri2 / s1 / q1
cmo / setatt / s1 / imt / 1,0,0 / 1
cmo / setatt / s1 / itetclr / 1,0,0 / 1
cmo / copy / s2 / s1
cmo / setatt / s2 / zic / 1,0,0 / 1.
cmo / copy / s3 / s1
math / multiply / s3 / zic / 1,0,0 / s3 / xic / 0.12
math / add / s3 / zic / 1,0,0 / s3 / zic / 0.77
cmo / copy / s4 / s1
cmo / setatt / s4 / zic / 1,0,0 / 3.
dump / avs / t1.inp / s1
dump / avs / t2.inp / s2
dump / avs / t3.inp / s3
dump / avs / t4.inp / s4""".split('\n')


def pinched(name, pinch):
    """stack the sheets, fill, make tets, and ask plc_check"""
    return ['cmo / create / st_' + name,
            'stack / layers / avs / t1.inp,1 / t2.inp,2 / t3.inp,3 / '
            't4.inp,3 / &', '  pinch %s' % pinch,
            'stack / fill / pr_%s / st_%s' % (name, name),
            'hextotet / 3 / mo_%s / pr_%s' % (name, name),
            'cmo / select / mo_' + name, 'filter / 1,0,0',
            'rmpoint / zero_volume / 1.e-12', 'rmpoint / compress',
            'resetpts / itp',
            'extract / surfmesh / 1,0,0 / sf_%s / mo_%s' % (name, name),
            'compute / plc_check / sf_%s / t_min, %s' % (name, T_MIN),
            DUMP % ('co17_' + name, name)]


def checked(name, model, t_min):
    """the surfaces of a mesh, and plc_check on them"""
    return ['extract / surfmesh / 1,0,0 / sf_%s / mo_%s' % (name, model),
            'compute / plc_check / sf_%s / t_min, %s' % (name, t_min)]


DECKS = {
    'co21_sheets': one('co21', 'sheets') + checked('b', 'out', T_MIN) +
    again('co21', 'sheets', ' / prefer, 1', 'p1') +
    checked('c', 'p1', T_MIN) + one('co21', 'turned', name='far') +
    checked('d', 'far', T_MIN),
    'co23_two_cuts': one('co23', 'two') + checked('b', 'out', T_MIN),
    'co22_2d_middle': one('co22', 'wedge4') +
    again('co22', 'wedge4', ' / prefer, 1', 'p1'),
    'co18_waves': [READ % ('waves', 'waves')] +
    checked('a', 'waves', 5) + again('co18', 'waves', '', 'out', 5) +
    checked('b', 'out', 5),
    'co19_2d_waves': one('co19', 'waves2', t_min=5),
    'co20_2d_wedge': one('co20', 'wedge2') +
    again('co20', 'wedge2', ' / prefer, 1', 'p1') +
    again('co20', 'wedge2', ' / over, 2', 'o20') +
    one('co20', 'turned2', name='far') +
    one('co20', 'down2', name='down') + [
        # vertices of units on their own (parent and child), in 2D space
        'cmo / create / mo_kids / / / triplane', 'read / avs / wedge2.inp / '
        'mo_t', 'cmo / delete / mo_kids', 'cmo / copy / mo_kids / mo_t',
        'cmo / select / mo_kids', 'resetpts / itp', 'settets / newtets'] +
    again('co20', 'kids', '', 'kid') +
    one('co20', 'blocks2', t_min=0.3, name='isle') + [
        # a mesh object with two dimensions stays one
        'cmo / create / mo_plane / / / triplane',
        'createpts / xyz / 5,5,1 / 0. 0. 0. / 1. 1. 0. / 1,1,1',
        'cmo / setatt / mo_plane / imt / 1,0,0 / 1', 'connect / noadd',
        'cmo / setatt / mo_plane / itetclr / 1,0,0 / 1',
        COND % ('two', 'plane', 0.1),
        'cmo / printatt / mo_two / ndimensions_geom'],
    'co01_wedge': one('co01', 'wedge'),
    'co02_over': one('co02', 'wedge', ' / over, 1.2', name='o12') +
    again('co02', 'wedge', ' / over, 2', 'o20'),
    'co03_prefer': one('co03', 'wedge', ' / prefer, 1', name='p1') +
    again('co03', 'wedge', ' / prefer, 1, 3', 'p13') +
    again('co03', 'wedge', ' / prefer, 3, 1', 'p31') +
    again('co03', 'wedge', ' / prefer, 9, 2', 'p92'),
    'co04_nothing': one('co04', 'even', t_min=0.1),
    'co05_gone': one('co05', 'even'),
    'co06_stack': one('co06', 'stack'),
    'co07_tilted': one('co07', 'tilted', name='tilt') +
    one('co07', 'utm', name='far'),
    'co08_children': [
        READ % ('wedge', 'wedge'), 'cmo / select / mo_wedge',
        'resetpts / cell_color', 'resetpts / itp', 'settets / newtets',
        'cmo / printatt / mo_wedge / itp1 / minmax'] +
    again('co08', 'wedge', '', 'out'),
    'co09_quarter': one('co09', 'under40', ' / prefer, 4', name='u40') +
    one('co09', 'under60', ' / prefer, 4', name='u60'),
    'co10_island': one('co10', 'blocks', t_min=0.3),
    'co11_errors': SETUP_ERRORS + [c for c, _ in ERRORS] +
    again('co11', 'wedge', '', 'out'),
    'co12_check': [
        READ % ('crossed', 'crossed'),
        'extract / surfmesh / 1,0,0 / mo_s1 / mo_crossed',
        'compute / plc_check / mo_s1 / t_min, %s' % T_MIN] +
    again('co12', 'crossed', '', 'out') + [
        'extract / surfmesh / 1,0,0 / mo_s2 / mo_out',
        'compute / plc_check / mo_s2 / t_min, %s' % T_MIN],
    'co14_carried': one('co14', 'carried', ' / prefer, 1'),
    'co15_hills': one('co15', 'hills') +
    again('co15', 'hills', ' / prefer, 5, 2', 'pre', 0.31) +
    again('co15', 'hills', '', 'thick', 0.5) + [
        q for n in (1, 2, 3)
        for q in one('co15', 'last%d' % n, name='out%d' % n) +
        again('co15', 'last%d' % n, '', 'thick%d' % n, 0.5)],
    'co16_manual': EXAMPLE.strip().split('\n'),
    'co17_pinch_out': SHEETS + pinched('zero', '0.') +
    pinched('step', '0.265') + [
        COND % ('out', 'zero', T_MIN),
        'extract / surfmesh / 1,0,0 / sf_out / mo_out',
        'compute / plc_check / sf_out / t_min, %s' % T_MIN,
        DUMP % ('co17_out', 'out')],
    'co13_replace': [
        READ % ('numbers', 'numbers'),
        'cmo / create / mo_out / / / hex',
        'createpts / brick / xyz / 3,3,3 / 0. 0. 0. / 1. 1. 1. / 1,1,1',
        COND % ('out', 'numbers', T_MIN),
        'dump / avs / co13_out.inp / -def-',
        'dump / avs / co13_same.inp / mo_numbers'],
}


def main(work):
    """Write everything into the folder work."""
    for name, make in MODELS.items():
        X, T, U = make()
        C.write_avs(os.path.join(work, name + '.inp'), X, T, U)
        if name == 'wedge':
            T = [(t[0], t[2], t[1], t[3]) if i % 200 == 7 and i < 800 else t
                 for i, t in enumerate(T)]
            C.write_avs(os.path.join(work, 'flipped.inp'), X, T, U)
    for name, deck in DECKS.items():
        with open(os.path.join(work, name + '.lgi'), 'w') as f:
            f.write('\n'.join(deck + ['finish', '']))
    print('%d decks, %d meshes' % (len(DECKS), len(MODELS)))


if __name__ == '__main__':
    main(sys.argv[1])
