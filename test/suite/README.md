# LaGriT test suite

Tests that run LaGriT decks and judge the results against answers worked out
independently (exact spacing, exact interpolated values, documented point
distributions, valid and Delaunay meshes), not only against a stored copy of
an earlier output. Each suite is a folder with its own `00README`, runner,
checker and a results page with pictures.

This suite is meant to replace the older `test/level01`–`level03` tests run by
`test/runtests.py`. Until every level01 test has been converted, the suite
`test_lagrit_upstream` runs all of level01 exactly as `runtests.py` judges it
(plus checks for crashes, unfinished runs and one-line differences), so
nothing is lost in the meantime.

## Quick start

From this folder, after building LaGriT in `build/` at the top of the
checkout:

```
sh run_all.sh                 # every suite, about 5 to 11 minutes
JOBS=4 sh run_all.sh          # the same, 4 suites at a time
BIG=1 sh run_all.sh           # also the slow parts, about 10 minutes more
sh run_all.sh /path/to/lagrit # a different LaGriT
```

Then open `summary.html` in this folder: one row per suite, linking to each
suite's own page. Every runner can also be run alone from its folder (for
example `sh test_triangulate_2d_polygon/run_triangulate_tests.sh`) and writes
`summary.html` there, in the suite's folder (the checker writes it in `logs/`
and `lift_summary.py`, run by every runner on exit, moves it up one folder,
fixing its links into `logs/`; `logs/summary.html` is left as a page that
forwards to it).

Each runner uses `build/lagrit` of this checkout if it exists, else `lagrit`
on `PATH`, unless a path is given as the first argument. Requires: a POSIX
shell and Python 3 (standard library only).

Run `BIG=1 sh run_all.sh` after any change to `src/triangulate_lg.f` (tri21,
40,004 vertices) or to connect (the connect timing suite).

## Running less: side by side, by group, by what changed

During development most changes can affect only a few suites. Three settings
(they combine) make `run_all.sh` run less, or faster:

```
JOBS=4 sh run_all.sh             # 4 suites at a time (longest first); about
                                 # a third of the time on a 4-core machine
ONLY=connect sh run_all.sh       # the suites tagged connect (or a name: ONLY=test_recon)
ONLY=2d,quality sh run_all.sh    # any of several tags
QUICK=1 sh run_all.sh            # leave out the slow suites (20 s or more)
CHANGED=1 sh run_all.sh          # only the suites what changed since master can affect
CHANGED=connect3d-hull JOBS=4 sh run_all.sh   # ... since another branch or commit
```

**Tags** (in the `SUITES` list of `run_all.sh`): `poisson`, `createpts`,
`triangulate`, `connect`, `recon`, `refine`, `interpolate`, `quality`, `io`, `sets`,
`parser`, `upstream`, `errors`, `2d`, `3d`; `slow` (QUICK=1 leaves these out)
and `big` (BIG=1 only).

**CHANGED** compares the working tree (committed or not, and new files) with
the base, and `select_changed.py` picks the suites:

- a file in `src/` selects the suites whose runs execute at least one line of
  it, from `suite_sources.txt` (and suites that compile it themselves, like
  test_predicates); an include file selects the suites of every file that
  includes it;
- a file in a suite's folder selects that suite, and any suite that uses it
  (the letters suite uses test_poisson_3d's checker);
- a change to `test/level01` selects test_lagrit_upstream;
- docs, `.md` files, `.github`, PyLaGriT and examples select nothing;
- lines added to `run_all.sh` and `suite_sources.txt` for a new suite select
  that suite;
- anything else (CMake files, a source file the map has never seen,
  `run_all.sh` and the other shared scripts) runs everything.

The run prints the reason for each choice. `suite_sources.txt` is made by
running every suite on a LaGriT built with coverage counting (gcc and
gfortran): see the top of `make_suite_sources.py` (about 5 minutes on Linux).
Make it again now and then, and after adding a suite (until then the new
suite always runs).

**On GitHub** `ci_run.sh` chooses the suites. A push to master runs every
suite. A pull request runs the ones its changes can affect, as CHANGED does,
or the ones its description names, in a line of its own:

```
Suites: test_read_vtu, test_dump_vtu, test_avs_io
```

`Suites: all` runs every suite. A name that is not a suite is an error. The
line is read when the checks start: after changing it, run them again (**Re-run
all jobs** uses the old description; push a commit, or close and reopen the
pull request).

## The suites

| suite | what it tests | time |
|---|---|---|
| `test_poisson_command_errors` | `createpts / poisson_disk`: 31 bad commands and 6 warning cases, each reported clearly, no crash | 5 s |
| `test_poisson_2d` | the original 2D Poisson deck: uniform and variable h; spacing, h tracking, triangle quality | 6 s |
| `test_poisson_2d_shapes` | square at four h, hexagon, circle, ellipses: spacing, containment, quality | 4 s |
| `test_poisson_nonconvex` | sawtooth outlines across a sweep of h: where the clip stops reproducing the notches (stress test; some degraded results expected) | 7 s |
| `test_poisson_3d` | the original 3D Poisson deck (reduced box): spacing, tet quality, `.stor` coefficients | 60 s |
| `test_poisson_3d_refine_letters` | a 3D box graded from h = 0.16 at the letters "LaGriT" to 1.0 | 45 s |
| `test_poisson_sampler` | the 2D and 3D Poisson disk samplers against the exact h field (uniform, linear, narrow band; 3 seeds) | 45 s |
| `test_poisson_octree` | `3d_box` with `h_lookup octree`: spacing against the exact h, maximality, the h field in batches, seeds, `octree_k_factor`, the octree file read back, octree against `hex_grid` (time, memory, tet angles) | 15 s |
| `test_createpts` | `createpts` xyz, rtz, rtp, line, brick and error cases against the documentation | 30 s |
| `test_triangulate_2d_polygon` | `triangulate` on 41 polygons: collinear runs, dense boundaries, near-touching geometry, far-from-origin coordinates, combs, spirals, holes | 20 s |
| `test_connect_2d` | 2D `connect`: the same 400 points at the origin, at UTM-sized and negative offsets and in the yz and xz planes, a unit square at x = 1000, graded, stretched, round-off and cocircular point sets, two materials mixed without an interface, a spike of 0.1 degrees, a spot 1e-8 of the box, 3000 points on a circle; every point connected, the same triangles everywhere, exactly Delaunay and covering the convex hull (exact rational checks) | 5 s |
| `test_lagrit_upstream` | all 43 `test/level01` tests, judged as `runtests.py` does, plus crash and one-line-difference checks (`LEVEL2=1`: the Exodus tests too) | 30 s |
| `test_interpolate_compute` | `interpolate` voronoi / continuous / map and `compute` distance fields against independent answers, for every source cell type; keepatt with dudded vertices; points on edges and faces | 10 s |
| `test_distance_field` | `compute / distance_field` with the new `facet` option (exact distance to triangles, line segments, quads) against brute force on a triangle, spheres, a warped quad surface, a helix and a mixed mesh; the vertex option unchanged; bad sources refused | 30 s |
| `test_crush_thin_tets` | `crush_thin_tets` on planted needle, wedge, cap and sliver tets (inside and on the boundary), a jittered lattice and 3D Poisson disk meshes: quality before, trip by trip and after, and why each thin tet left survives | 15 s |
| `test_element_angles` | `cmo/addatt` dihedral and solid angle attributes (`ang_mind` ... `ang_maxr_solid`) and `quality` aspect / edge_ratio / edge_min / edge_max on 213 tets of known shape, very thin slivers, hex, prism, pyramid, triangle and quad, against an independent computation | 1 s |
| `test_improve_tets` | the new command `improve_tets` (improve the worst tet quality by smoothing and flips, vertex set kept) on uniform and graded 3D Poisson disk meshes: quality, validity, the box, the resolution, fixed boundary, pset, materials, refused commands | 6 s |
| `test_avs_io` | `read / avs` and `dump / avs`: every cell type, hybrid meshes, 0-based numbering, comments, each attribute section, the dump options; meshes compared with their files, dumps byte for byte with `golden/`; errors and warnings for bad files | 2 s |
| `test_transform` | `rotatept`, `rotateln`, `trans` (zero, center, original), `scale` in xyz, rtz, rtp, `coordsys`, `rm`: the place of every vertex after each command, against the exact one; distances kept by rotations; refused input | 2 s |
| `test_sets` | `pset`, `eltset`, `rmpoint`: every way to make a set, names used again, 64 sets of each kind, write and list, refused input; the members of every set after every command, against the exact ones; sets after `rmpoint / compress`, `cmo / copy`, `dump / lagrit` | 1 s |
| `test_addmesh` | `addmesh`: every option, for all kinds of cells, names used again, meshes missing or empty, refused input; every vertex and cell of mesh3 against what Python works out from mesh1 and mesh2 | 6 s |
| `test_stack` | `stack / layers` and `stack / fill`: every option, material numbers, file names, refused input; every elevation and cell against what Python works out from the surface files; `dump / lagrit` and `read / lagrit` in all forms, also files of V3.4.0 | 6 s |
| `test_lagrit_file` | `dump / lagrit` and `read / lagrit`: 9 kinds of meshes and geometries are written as ascii and binary, read in a new run and written again, and the run goes on: every number must be the same to the last bit; files of V3.4.0, damaged files | 4 s |
| `test_stl` | `dump / stl`: Python reads each file by the rules of the STL format and compares it with the mesh object; surfaces that are not closed, turned triangles, triangles without area, everything STL can not hold | 1 s |
| `test_extract` | `extract` plane (threepts, ptnorm, axes, abcd), isosurf, intrface, intrfac2 and network on hexes, tets, prisms, pyramids and a mixed mesh: exact areas, no holes, the normals, vertices on the surface; a rough field, a large plane, refused input | 5 s |
| `test_extract_surfmesh` | `extract / surfmesh` of triangle meshes in the x-y, x-z and y-z planes (GitHub #4) and of a tet mesh, against the source mesh | 1 s |
| `test_stor_utm` | `dump / stor` (every writer: the 3D default with compression all, graph and hybrid; the older `matbld3d_stor` with none and coefs; 2D) and `dump / pflotran` on the same mesh at the origin and at UTM coordinates (7e5, 3.2e6, 1.5e3): the files agree, the Voronoi volumes add up to the cells' volume, and match an independent computation; file-name roots of up to 32 characters keep their extensions | 2 s |
| `test_dump_coord` | `dump / coord` and `dump / fehm`: the .fehmn coor and elem lists for triangles, quads (GitHub #289), tets, hexes and prisms (a WARNING, no elem list), against the same mesh from `dump / avs` and by orientation | 1 s |
| `test_dump_vtu` | `dump / vtu`, the files for ParaView, binary and ascii: every cell type, a hybrid mesh, vertices alone, integer, real and vector attributes, UTM coordinates, the options and errors; compared with the same mesh from `dump / avs`, and every cell's volume positive in VTK's order | 1 s |
| `test_read_vtu` | `read / vtu`: every mesh of `test_dump_vtu` written, read and written again, the same byte for byte; files VTK itself wrote in every encoding and number type; voxels; meshes clipped with old and new VTK; damaged files | 2 s |
| `test_hextotet` | `hextotet` and `grid2grid`: every option on hex, prism, quad and pyramid meshes (issue #214), option 5 on separate, turned and ring-shaped pieces, defaults, and options that do not fit the cells refused | 1 s |
| `test_set_logic` | `eltset` and `pset` union / inter / not with 1 to 4 sets, every member against the definitions | 1 s |
| `test_cmo_commands` | cmo / delatt and DELATT with -all-, cmo / status of a deleted mesh object, math with imt, setatt with a word for a number (GitHub #163, #108, #159, #31, #55); commands with no mesh object or an empty one, quadxy with a count of 0, extract without cells: an ERROR; printatt of very small numbers | 1 s |
| `test_attributes` | `math`: every function and operator, integers and reals mixed, ranges and sets, one-value attributes, errors, `integrate` and `sum`; `cmo / addatt` sumnode, avgnode, minnode, maxnode, synthetic normals, and every keyword on an attribute that exists already, of the right and of the wrong kind; `sort` and `reorder`; `interpolate`: functions, flags, ties, keepatt; every value computed again in Python | 1 s |
| `test_edge_lengths` | `cmo / addatt` edge_lengths_min / max / mean against an independent computation | 1 s |
| `test_circumradius` | `cmo / addatt` circumradius on triangles and tets: needles, caps, slivers, inverted, at UTM coordinates, of zero area or volume, beside other cell types, a Delaunay mesh and its surface; every value against exact arithmetic | 1 s |
| `test_input_lines` | input lines up to 1024 characters, longer lines refused, cut tokens warned | 2 s |
| `test_long_names` | file names up to 132 characters in read, dump, infile and the set writers; WARNING for long tokens used cut | 2 s |
| `test_connect_options` | `connect` options in 2D and 3D: `noadd`, `check_interface`, `old_order` in any position, the point range with or without `delaunay`, the deprecated enclosing tet / triangle coordinates, a mesh object for hexes or quads (an ERROR), the number of progress lines | 2 s |
| `test_connect_exact` | 3D `connect`, `connect / exact` (with its default desliver pass) and `connect / exact / desliver, 0` on grids, grids jittered by 1e-14 to 1e-3, random points, a thin box and an rtp sphere; every mesh checked with exact rational arithmetic (Delaunay, within 1e-10 with desliver; valid; nothing added or missing) | 60 s |
| `test_connect_desliver` | `connect / exact` with its default desliver pass (near-tie slivers removed by 3-2 and 4-4 flips) against `connect / exact / desliver, 0` on random points, jittered lattices and conforming Voronoi seeds with three materials: valid exactly, Delaunay within the tolerance (exact), the same volume, the slivers left, and the two .stor files compared | 30 s |
| `test_predicates` | the exact orientation, in-circle and in-sphere tests of 2D and 3D connect against rational arithmetic on adversarial inputs (compiles two small C drivers; no lagrit) | 10 s |
| `test_connect_hull` | 3D `connect` fills to the convex hull: random, graded, thin, UTM-sized and jittered-grid point sets with plain connect, `exact` and `nohull`; validity, the hull volume covered (an independent hull), exact Delaunay | 20 s |
| `test_recon` | `recon / 0` and `recon / 1` in 2D and 3D, one and two materials: Delaunay after the flips, obtuse boundary angles, where added vertices go, the boundary, the area or volume of each material (exact rational checks); KNOWN: `recon / 1` in 3D breaks Delaunay and writes a stray GMV file, a mesh without parent / child vertices stops LaGriT | 10 s |
| `test_refine` | `refine` and `refine2d` on meshes of a few cells, 246 small runs: every criterion with every refine type on tri, tet, quad and hex, point sets inclusive and exclusive, materials and `itp1`, `rivara`, `cel`, `roughness`, `interface`, `edge_list`, `addpts`, `spawn`, `amr`, random parts of a mesh, units of length and UTM coordinates; the new vertices must be exactly the ones the manual asks for; commands that do nothing say so | 8 s |
| `test_refine_examples` | the six input files on the manual page REFINE Examples, run as they are printed there: areas and volumes against the outlines, Delaunay, the largest cells on the rivers, the fault and at the wells, the grading of the quadtree and octree, the numbers in the tables of the page | 25 s |
| `test_connect_timing` | `BIG=1` only: connect time against vertex count for four vertex orders, and in 3D `connect / exact` with and without desliver on random points and a jittered lattice; every mesh checked | 6 min |
| `test_cv_check` | `compute / cv_check` (the control volumes of a tet mesh against the input surface): the distance of every face between materials over the cell size and over the local feature size, `bad_faces`, the volumes; flat layers and cubes with known answers, a sphere from mirrored vertices, a fault, a slanted spike and UTM coordinates against an independent brute-force computation; refused commands | 6 s |
| `test_short_reports` | the short reports of `compute / cv_check`, `dump / fehm`, `stor` and `control_volume`: one line for each check when all is good, every number and what to try when it is not (each suggestion is followed, and the result must be good), `mode / verbose`; the screen and `lagrit.out` say the same | 8 s |
| `test_plc_check` | `compute / plc_check` (is a triangle surface with materials fit to mesh from; its patches, feature lines and corners): a cube, a fault, prisms, a cylinder and a sphere, and surfaces with holes, wrong materials, bad triangles or a seam, each analyzed again by separate code; UTM coordinates, no materials, the options, refused commands; small angles; triangles that cross or touch, against every pair in exact fractions; the balls that a surface needs, against those of createpts | 35 s |
| `test_plc_labels` | `compute / plc_labels` (which material is on each side of every triangle of a surface without labels): a fault, random blocks with islands and hollows against a flood fill, spheres inside each other, linked rings, UTM coordinates, the order of the numbers, refused surfaces with their places; then the whole way to the Voronoi cells | 2 s |
| `test_condition` | `condition / thin_units` (cut off what is thinner than t_min in a mesh of tets, or of triangles in 2D, give it to the neighbors): wedges, stacks, blocks, folds and waves, with walls and volumes by hand; turned, at UTM coordinates, with child vertices; over, prefer, refused commands; with extract / surfmesh and plc_check | 8 s |
| `test_conforming_voronoi` | `createpts / conforming_voronoi` (vertices whose Voronoi cells follow the surfaces of a model, 2D and 3D), then connect, cv_check and dump / fehm: layers, dips, a fault, lens, sphere, wells, ridges and sharp edges, hfield, UTM coordinates, the examples of the manual page, refused commands. Volumes by hand; steady flow solved with the .stor file and compared with the exact head | 35 s |
| `test_cvor_rough` | `createpts / conforming_voronoi` on rough and steep closed surfaces, where it once stopped: cones of 14 and 100 sides, a rough sphere, three units with rough contacts; volumes from the triangles, vertices in their material; two rough spheres where a cell once stuck out through a tiny hole between the balls; a very large and a very small body in one model; ten models where it must stop and say why, checked with exact fractions; h_floor at a fold, and where surfaces cross | 50 s |
| `test_cv_dual_*` (16) | cv_dual (`src/cv_dual`, built as `build/cv_dual`, the command `dump / control_volume`, and the keyword `cv_dual` on `dump / stor`, `fehm`, `pflotran`, `zone_outside`): control volumes (Voronoi, median, hybrid) and their coefficients from Delaunay meshes; its kernels, options, mesh and Delaunay checks, fracture networks, parity with `dump / stor`, the control-volume policies, ParaView and matrix files, the LaGriT entry point, the command, the dump keyword, and cv_dual against matbld on LaGriT's own decks. `ONLY=cv_dual` runs them alone; `test_cv_dual_timing` only with `BIG=1`. Listed in `cv_dual_tools/README.md` | 15 s |

Times are for a Release build on a recent Mac.

## Conventions

Every runner
- takes the LaGriT path as its only argument (default above);
- deletes every output it expects before running, so a stale file can never
  pass as a new result;
- keeps each run's stdout, `lagrit.log` and `lagrit.out` under `logs/`;
- exits nonzero on any FAIL.

Every checker
- is Python 3, standard library only;
- prints one `key value` line per quantity;
- separates HARD checks, which decide PASS or FAIL, from MEASURED quantities,
  which are reported but not judged;
- defines each measure in its opening comment.

Results: PASS, FAIL, and in some suites KNOWN (a documented failure; the deck
says why in `# known:` lines) and FIXED (a KNOWN deck that now passes: the
run fails until its `# known:` lines are removed), REFUSED (LaGriT correctly
rejects the input) and REPORTED (an open question, not judged).

Meshes have VERTICES and CELLS. Older text in the Poisson suites still says
nodes and elements.

## Adding a test

Copy a deck in the suite closest to what you are testing, change it, and add
its expected result the way that suite's `00README` describes (in several
suites, header lines at the top of the deck say what to check). Prefer an
answer the checker can compute itself over a stored output. Generated inputs
come from the suite's `make_*.py` script with fixed seeds, so they are the
same on every machine.

## Not run by run_all.sh

`test_poisson_3d_refine_letters/timing/time_letters.sh` is not a test: it
splits the letters demo's run time into field build, sampling and connect.

## What git keeps

Only decks, inputs, scripts and READMEs. Everything a run writes (`work/`,
`logs/`, pictures, `summary.html`, `run_all.log`) is listed in `.gitignore`.
