"""check_options.py WORK LOGS

test_cv_dual_options: judges each case of cases.txt (run by
run_options_tests.sh in WORK/NAME) and writes summary.html in this
suite's folder, with a picture in LOGS. Python 3 standard library.
Exit status 1 on any FAIL.

Every case: the exit status is the one cases.txt expects.
Cases that must succeed write exactly the files listed in EXPECT
below and nothing else (no stray voronoi.stor). Refused cases print a
message naming the offending token and write no output file (or, for
a mesh that fails the Delaunay check, only the files in EXPECT).

Measures:
  zero set   the vertex pairs a run leaves out are exactly the pairs of
             the zero_area keep run with |A| <= zero_tol d^2 (tets) or
             zero_tol d (triangles); A and d from the keep run
  same       two .stor files hold the same matrix: same pairs, values
             within 1e-14 of the largest, same volumes
  order      two runs with the same options in a different order write
             identical files (the .stor date line aside)
  copy       the report file holds the screen output line for line
  round_off  with delaunay_tol 0, every facet flagged has
             |delta/L| < 1e-15
"""

import math
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'cv_dual_tools'))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'test_cv_dual_voronoi_gold'))
from svgdraw import Svg, Projector  # noqa: E402
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'cv_dual_tools'))
import stor_compare  # noqa: E402
from check_voronoi_gold import (read_stor, stor_pairs, read_uge,  # noqa
                                read_inp, edges_of)

INPUTS = {'mesh_2D.inp', 'mesh_3D.inp', 'simple_3D.inp', 'run.out',
          'imt_short.inp', 'imt_long.inp', 'near_3D.inp', 'two_scale.inp',
          'run.rc'}

# files each successful case must write (and no others)
EXPECT = {
    'default_out': ['voronoi.stor'],
    'three_outputs': ['a.stor', 'a.uge', 'a_MESH'],
    'tough2_alias': ['a_MESH'],
    'order_a': ['a.stor'], 'order_b': ['a.stor'],
    'keep': ['a.stor'], 'remove': ['a.stor'], 'tol_zero': ['a.stor'],
    'tol_big': ['a.stor'], 'cube_keep': ['a.stor'],
    'cube_remove': ['a.stor'], 'tri_keep': ['a.uge'],
    'tri_remove': ['a.uge'], 'compress_on': ['a.stor'],
    # near_3D's moves leave 2 facets a hair from Delaunay (reported,
    # far inside delaunay_fatal): violations.vtu beside the .stor
    'near_keep': ['a.stor', 'violations.vtu'],
    'near_default': ['a.stor', 'v.pvd', 'v_mesh.vtu', 'v_cells.vtu',
                     'violations.vtu'],
    'near_tol_zero': ['a.stor', 'violations.vtu'], 'scale_on': ['a.stor'],
    'scale_off': ['a.stor'],
    'pv_stale': ['a.stor', 'v.pvd', 'v_mesh.vtu', 'v_cells.vtu'],
    'compress_off': ['a.stor'], 'legacy_type': ['a.uge'],
    'legacy_tough': ['MESH_VORONOI'], 'legacy_compr': ['a.stor'],
    'imt_short': ['a_MESH'], 'imt_long': ['a_MESH'],
    'excl_full': ['a.stor', 'a.uge', 'a_MESH'],
    'excl_2': ['a.stor', 'a.uge', 'a_MESH'],
    'excl_absent': ['a.stor', 'a.uge', 'a_MESH'],
    'mx_files': ['a.stor', 'm.vtu', 'm.vti'],
    'mx_noext': ['a.uge', 'mm', 'mm.vti'],
    'hdr_blend': ['a.stor'], 'hdr_median': ['a.stor'],
    'hdr_hybrid': ['a.stor'],
    'check_only': [], 'report': ['a.report', 'a.stor'],
    'timing_on': ['a.stor'],
    'tol_zero_ties': ['a.stor', 'ties.vtu'],
    'cv_hybrid': ['a.stor', 'a.vtu'], 'cv_alpha_vor': ['a.stor', 'a.vtu'],
    'blend_alpha': ['a.uge'],
    'pv_files': ['a.stor', 'v.pvd', 'v_mesh.vtu', 'v_cells.vtu'],
    'pv_faces': ['a.stor', 'v.pvd', 'v_mesh.vtu', 'v_cells.vtu',
                 'v_faces.vtu'],
    'pv_2d_faces': ['a.uge', 'v.pvd', 'v_mesh.vtu', 'v_cells.vtu'],
    'pv_box': ['a.stor', 'v.pvd', 'v_mesh.vtu', 'v_cells.vtu'],
    # exit 1 by design, with the violations file
    'tol_zero_strict': ['ties.vtu'],
}

# text each refused case's message must contain
REFUSED = {
    'bad_keyword': 'zero_areas', 'no_value': 'zero_tol needs a value',
    'bad_zero_area': 'drop', 'bad_zero_tol': '-1',
    'text_zero_tol': 'small', 'bad_cv': 'centroid', 'twice': 'a.stor',
    'no_mesh': 'no mesh', 'missing_mesh': 'nothere.inp',
    'tol_zero_strict': 'not Delaunay', 'bad_tol': 'delaunay_tol -1',
    'bad_fatal': 'delaunay_fatal -1',
    'text_tol': 'delaunay_tol tiny', 'bad_check_only': 'check_only maybe',
    'report_twice': 'a.stor given twice',
    'vtu_twice': 'a.uge given twice', 'over_mesh': 'is the mesh',
    'bad_timing': 'timing maybe',
    'no_alpha': 'cv blend needs alpha',
    'alpha_not_blend': 'alpha is for cv blend',
    'bad_alpha': 'alpha 1.5', 'hyb_tol_median': 'hybrid_tol is for cv hybrid',
    'bad_alpha_min': 'alpha_min -0.1', 'bad_iter': 'hybrid_iter 0',
    'text_iter': 'hybrid_iter 2.5', 'alpha_twice': 'a.stor given twice',
    'bad_subset': 'paraview_subset corner',
    'box_short': 'box needs 6 numbers',
    'mat_text': 'material needs a material number',
    'bad_format': 'vtu_format hex', 'bad_layout': 'vtu_layout old',
    'pv_over_stor': 'v_cells.vtu given twice',
    'bins_alone': 'matrix_bins needs matrix',
    'bad_bins': 'matrix_bins 0: must be a whole number >= 1',
    'mx_twice': 'm.vti given twice',
    'excl_noforce': 'exclude_force writes it anyway',
    'excl_all': 'exclude leaves no vertex',
    'excl_novalue': 'exclude needs one or more material numbers',
    'excl_text': 'exclude: ghost is not a material number',
}

TOL = 1e-14
results = []
nfail = 0


def put(case, check, val, verdict):
    global nfail
    if verdict == 'FAIL':
        nfail += 1
    results.append((case, check, val, verdict))
    print('%s_%s %s %s' % (case, check, val, verdict))


def read_cases():
    cases = []
    with open(os.path.join(HERE, 'cases.txt')) as f:
        for ln in f:
            if ln.startswith('#') or '|' not in ln:
                continue
            name, ex, args, about = [t.strip()
                                     for t in ln.split('|', 3)]
            cases.append((name, int(ex), args, about))
    return cases


POLICY = {'voronoi': 'Voronoi', 'median': 'Median', 'blend': 'Blend',
          'hybrid': 'Hybrid'}


def header_ok(path, args):
    """'as the arguments', or what differs: line 1 names the policy,
    line 2 ends with the command, (cv_dual ARGUMENTS)."""
    a = args.split()
    kv = {}
    for k, t in enumerate(a):
        if t.startswith('-') and len(t) > 1 and not t[1].isdigit():
            nxt = a[k + 1] if k + 1 < len(a) else ''
            kv[t[1:]] = nxt if not nxt.startswith('-') or \
                nxt[1:2].isdigit() else ''
    cv = kv.get('cv', 'voronoi')
    with open(path) as fh:
        l1 = fh.readline().rstrip('\n')
        l2 = fh.readline().rstrip('\n')
    if l1 != ('fehmstor ascir8i4 LaGriT Sparse Matrix %s Coefficients'
              % POLICY[cv]):
        return 'line 1 is %r' % l1
    want2 = ' Linear Diffusion Model (cv_dual %s)' % ' '.join(args.split())
    if l2[26:30] not in ('2-D ', '3-D ') or not l2.endswith(want2):
        return 'line 2 is %r' % l2
    if stor_compare.read_stor(path)['writer'] != 'cv_dual':
        return 'stor_compare does not find the writer'
    return 'as the arguments'


def dist(xyz, i, j):
    return math.dist(xyz[i], xyz[j])


def zero_set(c, xyz, ndim, tol):
    """Pairs (i < j) of matrix c whose area is zero by zero_tol."""
    z = set()
    for (i, j), v in c.items():
        if i < j:
            d = dist(xyz, i, j)
            if abs(v) * d <= tol * d ** (ndim - 1):
                z.add((i, j))
    return z


def upper(c):
    return {k for k in c if k[0] < k[1]}


def same_matrix(s1, s2):
    c1, c2 = stor_pairs(s1), stor_pairs(s2)
    if set(c1) != set(c2):
        return 'different pairs'
    sc = max(abs(v) for v in c1.values())
    dc = max(abs(c1[k] - c2[k]) for k in c1) / sc
    sv = max(abs(v) for v in s1['vol'])
    dv = max(abs(a - b) for a, b in zip(s1['vol'], s2['vol'])) / sv
    if dc > TOL or dv > TOL:
        return 'values differ by %.1e, volumes by %.1e' % (dc, dv)
    return ''


def check_exclude(ran):
    lines = open(os.path.join(ran['excl_full'], 'imt_short.inp')).read() \
        .split('\n')
    nn, nc, nnd = (int(v) for v in lines[0].split()[:3])
    k = 1 + nn + nc
    nat = int(lines[k].split()[0])
    imt = [int(float(lines[k + 1 + nat + i].split()[1])) for i in range(nn)]
    keep = [i for i in range(nn) if imt[i] != 2]
    new = {old: n for n, old in enumerate(keep)}
    full = read_stor(os.path.join(ran['excl_full'], 'a.stor'))
    ex = read_stor(os.path.join(ran['excl_2'], 'a.stor'))
    cf, ce = stor_pairs(full), stor_pairs(ex)
    want = {(new[i], new[j]): v for (i, j), v in cf.items()
            if i in new and j in new}
    ok_n = ex['neq'] == len(keep)
    ev = max([abs(ex['vol'][n] - full['vol'][o]) / max(abs(full['vol'][o]),
              1e-300) for n, o in enumerate(keep)] or [0.0]) if ok_n else 1
    ok_p = set(ce) == set(want)
    ec = max([abs(ce[q] - want[q]) / max(abs(want[q]), 1e-300)
              for q in want if q in ce] or [0.0])
    lost = sum(1 for (i, j) in cf if (i in new) != (j in new)) // 2
    good = ok_n and ok_p and ev <= TOL and ec <= TOL
    put('excl_2', 'stor', '%d of %d vertices kept (material 2: %d '
        'excluded), %d connections as in excl_full (%d to excluded '
        'vertices left out); volumes within %.1e, coefficients within '
        '%.1e' % (ex['neq'], full['neq'], nn - len(keep), len(ce) // 2, lost,
                  ev, ec), 'PASS' if good else 'FAIL')
    # .uge: the same cells (volume last) and connections, renumbered
    try:
        cf_, nf_ = read_uge(os.path.join(ran['excl_full'], 'a.uge'))
        ce_, ne_ = read_uge(os.path.join(ran['excl_2'], 'a.uge'))
        wv = {new[i - 1] + 1: v[3] for i, v in cf_.items() if i - 1 in new}
        wc = {}
        for (a, b), v in nf_.items():
            if a - 1 in new and b - 1 in new:
                wc[(new[a - 1] + 1, new[b - 1] + 1)] = v[3]
        gv = {i: v[3] for i, v in ce_.items()}
        gc = {q: v[3] for q, v in ne_.items()}
        gu = (gv == wv and set(gc) == set(wc) and
              all(abs(gc[q] - wc[q]) <= TOL * max(abs(wc[q]), 1e-300)
                  for q in wc))
        put('excl_2', 'uge', '%d cells and %d connections, as in '
            'excl_full renumbered' % (len(gv), len(gc)),
            'PASS' if gu else 'FAIL')
    except (ValueError, IndexError, KeyError) as e:
        put('excl_2', 'uge', 'cannot read: %r' % e, 'FAIL')
    m2 = open(os.path.join(ran['excl_2'], 'a_MESH')).read()
    ele = m2.split('CONNE')[0].split('\n')[1:]
    mats = set(ln[15:20].strip() for ln in ele if ln.strip())
    nel = sum(1 for ln in ele if ln.strip())
    put('excl_2', 'tough', '%d elements, materials %s' %
        (nel, ' '.join(sorted(mats))),
        'PASS' if nel == len(keep) and mats == {'1'} else 'FAIL')
    # the report: the negatives the files carry, apart from the whole
    # mesh's
    o2 = open(os.path.join(ran['excl_2'], 'run.out')).read()
    ok = ('cv_dual: exclude: negative A(ij) written 0, excluded ' in o2
          and 'cv_dual: exclude: negative volumes written 0, excluded '
          in o2)
    put('excl_2', 'negatives', 'written and excluded counted apart',
        'PASS' if ok else 'FAIL')
    # the last block: the mesh without the ghosts, with a verdict
    last = o2[o2.rfind('COMPUTATIONAL MESH'):]
    ok = ('WHOLE MESH, WITH GHOSTS' in o2 and
          last.startswith('COMPUTATIONAL MESH, WITHOUT GHOSTS') and
          '  vertices%28d\n' % len(keep) in last and
          'RESULT: ' in last)
    put('excl_2', 'last block', 'the kept vertices and a RESULT' if ok
        else 'not as it should be', 'PASS' if ok else 'FAIL')
    if 'excl_absent' in ran:
        # a number that no vertex has: said, and one check that fails
        o7 = open(os.path.join(ran['excl_absent'], 'run.out')).read()
        ok = ('WARNING: cv_dual: exclude, 7: no vertex has this imt' in o7
              and 'WITH GHOSTS' not in o7 and 'LOOK AT THIS' in o7)
        put('excl_absent', 'warning', 'exclude, 7: no vertex has this imt'
            if ok else 'no warning', 'PASS' if ok else 'FAIL')
        same = all(open(os.path.join(ran['excl_absent'], f)).read()
                   .split('\n')[2:] ==
                   open(os.path.join(ran['excl_full'], f)).read()
                   .split('\n')[2:] for f in ('a.stor',)) and all(
            open(os.path.join(ran['excl_absent'], f)).read() ==
            open(os.path.join(ran['excl_full'], f)).read()
            for f in ('a.uge', 'a_MESH'))
        put('excl_absent', 'same', 'the same files as excl_full (the '
            '.stor from its third line)' if same else 'files differ',
            'PASS' if same else 'FAIL')


def main():
    work, logs = sys.argv[1], sys.argv[2]
    gold = os.path.join(os.path.dirname(HERE), 'test_cv_dual_voronoi_gold',
                        'inputs')
    mesh = {n: read_inp(os.path.join(gold, n + '.inp'))
            for n in ('mesh_2D', 'mesh_3D', 'simple_3D')}
    cases = read_cases()
    ran = {}
    for name, expect, args, about in cases:
        d = os.path.join(work, name)
        try:
            rc = int(open(os.path.join(d, 'run.rc')).read())
            out = open(os.path.join(d, 'run.out')).read()
        except (OSError, ValueError):
            put(name, 'ran', 'no run.rc', 'FAIL')
            continue
        ran[name] = d
        put(name, 'exit', '%d (expected %d)' % (rc, expect),
            'PASS' if rc == expect else 'FAIL')
        made = sorted(set(os.listdir(d)) - INPUTS)
        if expect == 0:
            want = sorted(EXPECT.get(name, []))
            put(name, 'files', ' '.join(made) or 'none',
                'PASS' if made == want else 'FAIL')
        else:
            want = sorted(EXPECT.get(name, []))
            put(name, 'no_output' if not want else 'files',
                ' '.join(made) or 'none',
                'PASS' if made == want else 'FAIL')
            txt = REFUSED.get(name, '?')
            put(name, 'message', '"%s" in message' % txt,
                'PASS' if txt in out else 'FAIL')

    def stor(case):
        return read_stor(os.path.join(ran[case], 'a.stor'))

    # tough2, the keyword's older name: the same MESH as tough
    if 'tough2_alias' in ran and 'three_outputs' in ran:
        a = open(os.path.join(ran['three_outputs'], 'a_MESH')).read()
        b = open(os.path.join(ran['tough2_alias'], 'a_MESH')).read()
        put('tough2_alias', 'same', 'MESH equal to three_outputs\'s '
            '(tough)' if a == b else 'MESH differs from tough\'s',
            'PASS' if a == b else 'FAIL')

    # the vertex material read under either name (imt1 or
    # integer_material_type): the same TOUGH file, 2 materials
    if 'imt_short' in ran and 'imt_long' in ran:
        a = open(os.path.join(ran['imt_short'], 'a_MESH')).read()
        b = open(os.path.join(ran['imt_long'], 'a_MESH')).read()
        ele = a.split('CONNE')[0].split('\n')[1:]
        mats = set(ln[15:20].strip() for ln in ele if ln.strip())
        put('imt_long', 'material', 'the same MESH as imt_short; '
            'materials %s' % ' '.join(sorted(mats)),
            'PASS' if a == b and mats == {'1', '2'} else 'FAIL')

    # exclude: the kept vertices (imt1 not 2) in their order, their
    # volumes and the coefficients between two of them, as in the
    # whole-mesh run; the .uge and TOUGH files the same way
    if 'excl_full' in ran and 'excl_2' in ran:
        check_exclude(ran)

    # every .stor's header: line 1 names the policy; line 2 is LaGriT's
    # text ending (cv_dual), then the run's settings (from the
    # case's arguments here); stor_compare still finds the writer
    for name, expect, args, about in cases:
        if name not in ran or expect != 0:
            continue
        out = open(os.path.join(ran[name], 'run.out')).read()
        ol = [ln for ln in out.split('\n')]
        k = next((q for q, ln in enumerate(ol)
                  if ln.startswith('cv_dual: options')), None)
        opts = ''
        if k is not None:
            q = k + 1
            while q < len(ol) and ol[q].startswith('  '):
                q += 1
            opts = ' '.join(' '.join(ol[k:q]).split()[2:])
        put(name, 'options', 'the report lists every option, lines of '
            'at most 78', 'PASS' if opts.startswith('avs=') and
            'cv=' in opts and 'zero_tol=' in opts and
            all(len(ln) <= 78 for ln in ol[k:q]) else 'FAIL')
        for f in sorted(os.listdir(ran[name])):
            if not f.endswith('.stor'):
                continue
            path = os.path.join(ran[name], f)
            put(name, 'header', f + ': ' + header_ok(path, args),
                'PASS' if header_ok(path, args) == 'as the arguments'
                else 'FAIL')

    # zero_area and zero_tol on mesh_3D, against the keep run
    xyz3 = mesh['mesh_3D'][0]
    ck = stor_pairs(stor('keep'))
    nedge = len(upper(ck))
    for case, tol in (('remove', 1e-12), ('tol_big', 0.05),
                      ('default_out', 1e-12)):
        f = 'voronoi.stor' if case == 'default_out' else 'a.stor'
        c = stor_pairs(read_stor(os.path.join(ran[case], f)))
        gone = upper(ck) - upper(c)
        want = zero_set(ck, xyz3, 3, tol)
        put(case, 'zero_set', '%d of %d edges left out (zero by %g: %d)'
            % (len(gone), nedge, tol, len(want)),
            'PASS' if gone == want and not (upper(c) - upper(ck))
            else 'FAIL')
    put('keep', 'all_edges', '%d edges' % nedge,
        'PASS' if nedge == len(edges_of(mesh['mesh_3D'][1])) else 'FAIL')
    c0 = stor_pairs(stor('tol_zero'))
    gone = upper(ck) - upper(c0)
    put('tol_zero', 'zero_set', '%d left out, all with |A| <= 1e-12 '
        'd^2' % len(gone), 'PASS' if gone <= zero_set(ck, xyz3, 3, 1e-12)
        else 'FAIL')
    # every zero_area run has the same volumes
    vk = stor('keep')
    for case in ('remove', 'tol_zero', 'tol_big'):
        sv = max(vk['vol'])
        dv = max(abs(a - b) for a, b in zip(vk['vol'],
                                           stor(case)['vol'])) / sv
        put(case, 'volumes_unchanged', '%.1e' % dv,
            'PASS' if dv <= TOL else 'FAIL')

    # the local zero-area test: near_3D (mesh_3D moved by up to 1e-6,
    # the same cells) loses exactly mesh_3D's zero-area pairs, by the
    # default and by the local test alone (zero_tol 0); nothing written
    # has the wrong sign (a stored value is -A/d: above 0 is A < 0)
    want = zero_set(ck, xyz3, 3, 1e-12)
    nk = stor_pairs(stor('near_keep'))
    put('near_keep', 'all_edges', '%d edges' % len(upper(nk)),
        'PASS' if upper(nk) == upper(ck) else 'FAIL')
    for case in ('near_default', 'near_tol_zero'):
        c = stor_pairs(stor(case))
        gone = upper(nk) - upper(c)
        put(case, 'zero_set', '%d of %d edges left out (mesh_3D\'s '
            'zero-area pairs: %d)' % (len(gone), len(upper(nk)), len(want)),
            'PASS' if gone == want and not (upper(c) - upper(nk))
            else 'FAIL')
        neg = sum(1 for v in c.values() if v > 0)
        put(case, 'no_wrong_sign', '%d coefficients with A < 0' % neg,
            'PASS' if neg == 0 else 'FAIL')
    out = open(os.path.join(ran['near_default'], 'run.out')).read()
    ok = any(ln.split()[:3] == ['negative', 'A(ij)', '0']
             for ln in out.split('\n')) and \
        'local 5.0E-10' in out and \
        'no negative coefficients; v_negative.vtu not written' in out
    put('near_default', 'report', 'negative A(ij) 0, the local '
        'tolerance named, no v_negative.vtu said', 'PASS' if ok
        else 'FAIL')

    # triangles: .uge connections
    xyz2 = mesh['mesh_2D'][0]
    _, uk = read_uge(os.path.join(ran['tri_keep'], 'a.uge'))
    _, ur = read_uge(os.path.join(ran['tri_remove'], 'a.uge'))
    ck2 = {}
    for (i, j), v in uk.items():
        ck2[(i - 1, j - 1)] = v[3] / dist(xyz2, i - 1, j - 1)
    gone = {(i - 1, j - 1) for (i, j) in uk} - {(i - 1, j - 1)
                                                 for (i, j) in ur}
    want = zero_set(ck2, xyz2, 2, 1e-12)
    put('tri_remove', 'zero_set', '%d of %d connections left out'
        % (len(gone), len(uk)),
        'PASS' if gone == want and len(uk) == 16 else 'FAIL')

    # cube: picture of keep and remove
    ckc = stor_pairs(stor('cube_keep'))
    crc = stor_pairs(stor('cube_remove'))
    zc = upper(ckc) - upper(crc)
    put('cube_remove', 'zero_set', '%d of %d edges left out'
        % (len(zc), len(upper(ckc))),
        'PASS' if zc == zero_set(ckc, mesh['simple_3D'][0], 3, 1e-12)
        else 'FAIL')
    picture_cube(os.path.join(logs, 'zero_area.svg'), mesh['simple_3D'],
                 ckc, zc)

    # compress
    on, off = stor('compress_on'), stor('compress_off')
    bad = same_matrix(on, off)
    put('compress_off', 'same_matrix', bad or 'same', 'FAIL' if bad
        else 'PASS')
    put('compress_off', 'values_written', 'on %d, off %d of %d entries'
        % (on['nw'], off['nw'], off['ncoef']),
        'PASS' if on['nw'] < off['nw'] == off['ncoef'] else 'FAIL')
    # compress against each value's own size: two_scale's A/d run from
    # about 1e-9 to 1e5; every entry as without compression to 1e-14
    # of its own size, no sign changed, each copy its own values
    son, sof = stor('scale_on'), stor('scale_off')
    a, b = stor_pairs(son), stor_pairs(sof)
    worst, flips = 0.0, 0
    for k in b:
        m = max(abs(a.get(k, 0.0)), abs(b[k]))
        if m > 0:
            worst = max(worst, abs(a.get(k, 0.0) - b[k]) / m)
        if a.get(k, 0.0) * b[k] < 0:
            flips += 1
    put('scale_off', 'same_each', 'worst entry %.1e of its own size, '
        '%d signs changed, pairs %s' % (worst, flips,
                                        'equal' if set(a) == set(b)
                                        else 'DIFFER'),
        'PASS' if worst <= TOL and not flips and set(a) == set(b)
        else 'FAIL')
    put('scale_on', 'values_written', '%d (compress_on: %d)'
        % (son['nw'], on['nw']),
        'PASS' if son['nw'] >= 2 * on['nw'] - 1 else 'FAIL')
    lc = stor('legacy_compr')
    put('legacy_compr', 'compressed', '%d of %d' % (lc['nw'], lc['ncoef']),
        'PASS' if lc['nw'] < lc['ncoef'] else 'FAIL')

    # order of keywords
    a = open(os.path.join(ran['order_a'], 'a.stor')).read().split('\n')
    b = open(os.path.join(ran['order_b'], 'a.stor')).read().split('\n')
    put('order_b', 'identical', 'files equal but the date line',
        'PASS' if a[:1] + a[2:] == b[:1] + b[2:] else 'FAIL')

    # several outputs in one run, and legacy outputs
    _, u3 = read_uge(os.path.join(ran['three_outputs'], 'a.uge'))
    c3 = stor_pairs(read_stor(os.path.join(ran['three_outputs'],
                                           'a.stor')))
    nm = sum(1 for ln in open(os.path.join(ran['three_outputs'],
                                           'a_MESH'))
             if len(ln) > 10 and ln[5:10].strip() and ln[:5].strip()
             and not ln.startswith(('ELEME', 'CONNE')))
    put('three_outputs', 'consistent', '.stor %d, .uge %d, MESH %d '
        'connections' % (len(upper(c3)), len(u3), nm),
        'PASS' if len(upper(c3)) == len(u3) == nm else 'FAIL')
    _, ul = read_uge(os.path.join(ran['legacy_type'], 'a.uge'))
    put('legacy_type', 'uge', '%d connections' % len(ul),
        'PASS' if len(ul) == len(u3) else 'FAIL')

    # the mesh checks (phase 2)
    rep = open(os.path.join(ran['report'], 'a.report')).read()
    scr = open(os.path.join(ran['report'], 'run.out')).read()
    rl = [ln.rstrip() for ln in rep.splitlines()]
    sl = [ln.rstrip() for ln in scr.splitlines()]
    put('report', 'copy', '%d report lines, %d on screen' % (len(rl),
                                                             len(sl)),
        'PASS' if rl and rl == sl[:len(rl)] and
        'Delaunay check passed' in rep else 'FAIL')
    dl = vtu_values(os.path.join(ran['tol_zero_ties'], 'ties.vtu'),
                    'delta_over_L')
    tz = open(os.path.join(ran['tol_zero_ties'], 'run.out')).read()
    put('tol_zero_ties', 'warning', 'WARNING ... slightly not Delaunay'
        if 'slightly not Delaunay' in tz else 'no warning',
        'PASS' if 'slightly not Delaunay' in tz else 'FAIL')
    put('tol_zero_ties', 'round_off', '%d facets, largest abs(delta/L) '
        '%.1e' % (len(dl), max(map(abs, dl)) if dl else 0),
        'PASS' if dl and max(map(abs, dl)) < 1e-15 else 'FAIL')
    # a negatives file from an earlier run is removed when this run
    # has none
    st = open(os.path.join(ran['pv_stale'], 'run.out')).read()
    gone = not os.path.exists(os.path.join(ran['pv_stale'],
                                           'v_negative.vtu'))
    put('pv_stale', 'removed', 'the earlier v_negative.vtu removed, '
        'and said' if gone and 'removed the earlier v_negative.vtu' in st
        else 'still there or not said',
        'PASS' if gone and 'removed the earlier v_negative.vtu' in st
        else 'FAIL')
    same = (open(os.path.join(ran['over_mesh'], 'mesh_3D.inp')).read() ==
            open(os.path.join(gold, 'mesh_3D.inp')).read())
    put('over_mesh', 'mesh_unchanged', 'same as before' if same else
        'CHANGED', 'PASS' if same else 'FAIL')

    out = open(os.path.join(ran['timing_on'], 'run.out')).read()
    need = ['timing  read', 'timing  assembly', 'timing  write stor',
            'timing  total', 'timing  peak memory']
    miss = [k for k in need if k not in out]
    a = open(os.path.join(ran['timing_on'], 'a.stor')).read().split('\n')
    c = open(os.path.join(ran['default_out'], 'voronoi.stor')).read() \
        .split('\n')
    put('timing_on', 'timing lines', 'missing: ' + ', '.join(miss)
        if miss else 'read, assembly, write stor, total, peak memory',
        'FAIL' if miss else 'PASS')
    put('timing_on', 'same_stor', 'same as without timing (date aside)'
        if a[:1] + a[2:] == c[:1] + c[2:] else 'differs',
        'PASS' if a[:1] + a[2:] == c[:1] + c[2:] else 'FAIL')
    write_page(work, logs)
    print('failures %d' % nfail)
    return 1 if nfail else 0


def vtu_values(path, name):
    """The numbers of the cell-data array NAME of an ASCII .vtu."""
    import xml.etree.ElementTree as ET
    for a in ET.parse(path).iter('DataArray'):
        if a.get('Name') == name:
            return [float(v) for v in (a.text or '').split()]
    return []


def picture_cube(path, mesh, c, zero):
    """simple_3D (a unit cube, 5 tets) twice: zero_area keep, every
    edge with its A/d (zero-area ones dashed); zero_area remove, the
    connections left in the matrix."""
    xyz, cells = mesh
    W, H = 900, 470
    s = Svg(W, H)
    s.text(20, 24, 'zero_area on simple_3D (unit cube, 5 tets): keep '
           'and remove', size=14, bold=True)
    for k, (title, show_zero) in enumerate(
            (('zero_area keep: one connection per mesh edge (18)', True),
             ('zero_area remove (default): %d connections'
              % (18 - len(zero)), False))):
        x0 = 20 + k * 440
        s.text(x0, 54, title, size=12)
        pr = Projector(xyz, x0 + 20, 70, 380, 340, view='iso')
        for (a, b) in edges_of(cells):
            x1, y1 = pr(xyz[a])
            x2, y2 = pr(xyz[b])
            if (a, b) in zero:
                if show_zero:
                    s.line(x1, y1, x2, y2, color='#e67e22', width=1.8,
                           dash='5,3')
                    s.text(0.5 * (x1 + x2) + 4, 0.5 * (y1 + y2) - 3, '0',
                           size=10, color='#e67e22')
                continue
            s.line(x1, y1, x2, y2, color='#2b6cb0', width=1.6)
            s.text(0.5 * (x1 + x2), 0.5 * (y1 + y2) - 3,
                   '%.3g' % -c[(a, b)], size=10, anchor='middle',
                   color='#444')
        for p in xyz:
            x, y = pr(p)
            s.circle(x, y, 4, fill='#222')
    s.text(20, H - 14, 'Blue: connections in the matrix, labeled A/d. '
           'Orange dashed: the 6 face diagonals, whose Voronoi faces '
           'have zero area (co-spherical vertices).', size=11)
    s.save(path)


def esc(t):
    return (str(t).replace('&', '&amp;').replace('<', '&lt;')
            .replace('>', '&gt;'))


def write_page(work, logs):
    """One row per case: its name with a 'What it does' note that
    opens, the command, every check with its value and result, and
    the case's result (FAIL if any check failed)."""
    suite = os.path.dirname(os.path.abspath(logs))
    rel = os.path.relpath(logs, suite)
    h = ['<!doctype html><html><head><meta charset="utf-8">',
         '<title>test_cv_dual_options</title><style>',
         'body{font-family:Helvetica,Arial,sans-serif;margin:24px;'
         'max-width:1150px}',
         'td,th{padding:4px 8px;border-bottom:1px solid #ddd;'
         'font-size:13px;text-align:left;vertical-align:top}',
         'th{background:#f6f8fa}',
         '.PASS{color:#1a7f37;font-weight:bold}'
         '.FAIL{color:#c00;font-weight:bold}',
         'details summary{cursor:pointer;color:#0969da;font-size:12px}',
         'details p{max-width:330px;margin:4px 0}',
         'img{max-width:100%;border:1px solid #ccc;margin:8px 0}',
         'code{font-size:12px;background:#f6f8fa}</style></head><body>',
         '<p style="font-size:13px"><a href="../summary.html">&larr; all '
         'suites</a></p>',
         '<h1>test_cv_dual_options: %s</h1>' % ('PASS' if not nfail else 'FAIL'),
         '<p><b>What it does:</b> runs cv_dual once per case below on the '
         'three lanl/voronoi meshes and checks each run: the exit status, '
         'exactly the files it should write (and no others), and what is '
         'in them. The options are keyword / value pairs in any order: '
         '<code>stor</code>, <code>uge</code>, <code>tough</code> '
         '(outputs), <code>zero_area remove|keep</code>, '
         '<code>zero_tol</code>, <code>compress on|off</code>, '
         '<code>cv</code>, and lanl/voronoi\'s <code>-type -o '
         '-compress</code>. Refused commands must exit 1 with a message '
         'naming the bad token and write nothing. Open "What it does" '
         'under a case for the details; the cases are listed in '
         '<code>cases.txt</code>.</p>',
         '<p>The picture: the unit cube (5 tets) with '
         '<code>zero_area keep</code> (left: all 18 edges, the 6 zero-area '
         'face diagonals dashed) and the default <code>remove</code> '
         '(right: 12 connections).</p>',
         '<img src="%s/zero_area.svg" alt="zero_area">' % rel,
         '<table><tr><th>case</th><th>command</th><th>checks</th>'
         '<th>result</th></tr>']
    by_case = {}
    for case, check, val, res in results:
        by_case.setdefault(case, []).append((check, val, res))
    for name, expect, args, about in read_cases():
        rs = by_case.get(name, [])
        res = 'FAIL' if any(r == 'FAIL' for _, _, r in rs) or not rs \
            else 'PASS'
        checks = '<br>'.join('%s: %s <span class="%s">%s</span>'
                             % (esc(c), esc(v), r, r) for c, v, r in rs)
        h.append('<tr><td>%s<details><summary>What it does</summary>'
                 '<p>%s</p></details></td><td><code>cv_dual %s</code><br>'
                 '<span style="font-size:12px">expected exit %d</span>'
                 '</td><td>%s</td><td class="%s">%s</td></tr>'
                 % (esc(name), esc(about), esc(args), expect, checks,
                    res, res))
    h.append('</table><p>Run logs (each with its command and screen '
             'output): <a href="%s/">%s/</a></p></body></html>'
             % (rel, rel))
    with open(os.path.join(suite, 'summary.html'), 'w') as f:
        f.write('\n'.join(h) + '\n')


if __name__ == '__main__':
    sys.exit(main())
