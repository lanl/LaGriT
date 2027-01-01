LaGriT Release Notes: changes since V3.4.0
====================

These changes are on master and not yet in a release. The file is renamed
for the next release when its version number is chosen.

Previous release  LaGriT V3.4.0  Nov 20, 2026

### New capabilities

- **createpts / conforming_voronoi:** a new command that places the vertices
  of a mesh so that its Voronoi cells follow the surfaces of a model: every
  cell is in one material, and the faces of the cells lie on the surfaces,
  sharp edges and corners included. For control volume codes such as FEHM.
  In 3D from a surface of triangles, in 2D from lines, both with a material
  on each side (`extract / surfmesh`). The size is `h_ceiling` or an `hfield`, and
  smaller where the model asks for it. Then `connect / exact / noadd` (2D:
  `connect / noadd`) and `dump / fehm / ... / exclude` with the number of the
  vertices outside. Steady flow across flat contacts between materials is
  then exact to round-off. See
  [CREATEPTS/CONFORMING_VORONOI](../docs/commands/createpts/createpts_conforming_voronoi.md),
  with two examples in 2D and one in 3D. New suite test_conforming_voronoi.
- **Short reports, and mode / verbose / on | off:** `compute / cv_check`,
  `dump / fehm`, `stor`, `pflotran` and `control_volume` print what they
  compute, one line for each check, a table of the materials and the files
  with their sizes. If a check is not OK (LOOK), every number follows as
  before, and a line that begins with "Try:" where the numbers point to the
  reason: smaller cells, no thin parts, ghosts and `exclude`, or `connect`
  again. `mode / verbose / on` prints every line always. The screen and
  lagrit.out say the same, and the files are unchanged, but with `exclude`
  a violations file is written only if there are violations. See
  [MODE](../docs/commands/MODE.md). New suite test_short_reports.
- **Shorter screen output for input files:** no `Enter a command` (it is for a
  person who types) and none of LaGriT's own commands. `stack / layers`,
  `hextotet`, `condition / thin_units`, `extract / surfmesh`,
  `compute / plc_check`, `createpts / conforming_voronoi` and `connect` say in
  a few lines what came out, long steps with the time, and a run with checks
  ends with a summary. Vertices in no cell (connect could not connect them)
  are a check now: the result was GOOD before. Everything else is in
  `mode / verbose / on`. A command over 80 characters goes on in the next line
  with &, in lagrit.log too, so that file can be run again. The lines of
  `filter` and `rmpoint` are as before (dfnWorks reads them).
- **cmo / addatt / mo / circumradius / att_name:** a cell attribute with
  the radius of the circle through the vertices of each triangle, or of
  the sphere through the vertices of each tet, for example to select or
  color large and thin cells. The digits hold at UTM coordinates. Cells of
  zero area or volume get 1.0E+30, other cell types 0, each with a WARNING
  that gives the number of cells. See
  [cmo / addatt](../docs/commands/cmo/cmo_addatt.md). New suite
  test_circumradius.

- **condition / thin_units:** a new command that modifies the geometry of a
  tet model so that it can be meshed with a reasonable number of conforming
  Voronoi cells: thin parts, as where units pinch out, need very many very
  small ones. No unit is left thinner than `t_min`. Where a unit is thinner, it is
  cut off where it is 1.6 x `t_min` thick (`over`), through stacks of thin
  units at once, and that part goes to the units next to it (`prefer`: which
  ones first). Also for a model in 2D, a mesh of triangles. The surfaces between units do not move. It prints each unit's
  volume before and after. See [CONDITION](../docs/commands/CONDITION.md).
  New suite test_condition.

- **compute / plc_labels:** gives a surface of triangles its materials. It
  finds the regions that the triangles enclose, from the surface alone, and
  writes their numbers into `itetclr0` and `itetclr1`: 0 outside, then 1, 2,
  3, ... from the lowest center up. The triangles can be turned either way,
  any number can meet at an edge, and pieces can lie inside each other. A
  hollow is a region like the others. A bare surface is then ready for
  `createpts / conforming_voronoi`. See [COMPUTE](../docs/commands/COMPUTE.md).
  New suite test_plc_labels.

- **compute / plc_check / ... / t_min, distance:** is anything in the surface
  thinner, closer or shorter than this distance? Patches and feature lines
  that do not touch must be that far apart; those that touch may be closer
  only near where they touch, and must open at 15 degrees or more; feature
  lines must be that long. It prints the worst places with their materials,
  gaps and areas, and `Fit to mesh.` or `NOT fit to mesh.`; `thin, mo_thin`
  keeps the points for ParaView. See [COMPUTE](../docs/commands/COMPUTE.md).

- **compute / plc_check:** checks a surface of triangles with a material
  on each side before meshing from it: triangles of zero area or there
  twice, separate vertices at the same place, open edges and which
  materials they leave open, and materials that do not agree around an
  edge or are inside out. It finds the surface's smooth patches, feature
  lines (turns of more than `sharp_angle`, default 30 degrees; changes of
  material; edges not on two triangles) and corners. `lines, mo_lines`,
  `corners, mo_corners` and `patch, patch_name` keep them as mesh objects
  and a cell attribute. See [COMPUTE](../docs/commands/COMPUTE.md). New
  suite test_plc_check. It gives the smallest angle between two triangles and
  its place, with a NOTE under 10 degrees: a sharp wedge, or a fold in a scanned
  surface. Cells get very small there. The result stays GOOD. Triangles that
  cross or touch each other are found, too, exactly: then the surface is NOT fit
  to mesh. Before, such a surface was called GOOD.
- **compute / plc_check / mo_plc / h_ceiling, size:** how small will the cells of a
  conforming Voronoi mesh have to be, and where? Without making a mesh it counts
  the balls that `createpts / conforming_voronoi` would put on the surface, and
  names the places where many of them are close together and the two
  triangles that are to blame: one fold of 2 degrees took 70% of the balls on a
  scanned fist. `ball_size, size_name` keeps the smallest radius on each triangle,
  to color the surface by. See [COMPUTE](../docs/commands/COMPUTE.md#ball_size).
- **createpts / conforming_voronoi / ... / h_floor, size:** the smallest size of a
  cell at a surface. Folds and sharp wedges that need smaller cells are followed
  only roughly: on a scanned fist 19,843 cells in 7 s, where it was 1,171,082 in
  930 s. Where surfaces cross or touch there is then a WARNING and a mesh, not an
  ERROR. `compute / plc_check / mo_plc / h_ceiling, size` says how many balls there
  would be with three different floors. Without `h_floor` nothing changes. See
  [createpts / conforming_voronoi](../docs/commands/createpts/createpts_conforming_voronoi.md#h_floor).

- **compute / cv_check:** how well the control volumes of a tet mesh
  follow the input surface they were made for. For every control-volume
  face between two materials (or a material and an excluded ghost), the
  largest distance of its corners from the surface, over the size of its
  cell and over the surface's local feature size (geometry only: the
  thickness from compute / medial_axis, and the distance to other parts
  of the surface). It reports how many faces are beyond 5% and 10% and
  the worst, without and with the faces of zero area, the same per pair
  of materials, and each material's volume against the surface's.
  `bad_faces, mo_bad [, threshold]` makes the bad faces a mesh object of
  points with their ratios as attributes. See
  [COMPUTE](../docs/commands/COMPUTE.md). New suite test_cv_check.

- **compute / medial_axis:** for every vertex of a line mesh (2D) or a
  triangle surface (3D), the largest ball tangent there that holds no
  part of the surface. The ball centers become a new mesh object of
  medial points (the medial axis), twice the radius becomes a thickness
  attribute on the surface, and balls on the branches of wide corners
  are flagged so they can be removed. See [COMPUTE](../docs/commands/COMPUTE.md).

- **connect / exact / desliver [, tol]** (on by default with exact;
  `desliver, 0` turns it off): the slivers of near ties (four or more
  points on one circle or sphere to round-off, as the seeds of a
  conforming Voronoi mesh have; volume about 1e-17 of their size) are
  removed after connecting by 3-2 and 4-4 flips (find3to2 / flip3to2,
  find4to4 / flip4to4), each made only when the new tets are positive
  in the exact orientation test and every face they touch is Delaunay
  within tol (delta/L >= -tol, default 1e-10). Same total volume
  exactly; control volumes and coefficients the same to about tol. On
  50,644 conforming Voronoi seeds: 2,536 slivers, 2,365 removed, 171
  left; the createpts / rtp sphere: tets flat to round-off from 159 to
  16. Plain connect / desliver: a message, nothing done. See
  [CONNECT](../docs/commands/CONNECT1.md) and
  [connect notes](../docs/connect_notes.md). New suite
  test_connect_desliver; test_connect_exact now runs connect / exact
  with and without it.

- **createpts / poisson_disk / 3d_box / ... / face_lattice adaptive |
  uniform:** with the edge buffer on, the vertices on the six box faces
  can now follow the h field. `face_lattice adaptive` (the default with
  h_lookup octree and a control file) makes each face a quad mesh,
  refined with refine (a 2:1 balanced quadtree) until no quad is longer
  than face_lattice_factor x h at its corners (below); the sampler then
  fills the whole box and keeps POI_EDGE_BUFFER x face_lattice_factor x
  h away from the face vertices, so the Voronoi points of the tets on
  the faces lie inside the box and the coupling coefficients are
  positive. On a 10 x 10 x 5 box with h_spacing_scalar 0.05 and h from
  0.1 to 1: 911 vertices and no negative coefficients, against 158,991
  vertices and 13 negative
  coefficients with the lattice at h_spacing_scalar (`face_lattice
  uniform`, the only lattice before; still the default for a uniform h
  and with h_lookup hex_grid). A deck with a control file and the edge
  buffer on now gets the adaptive faces; add `face_lattice uniform` for
  its old vertices.

- **createpts / poisson_disk / 3d_box / ... / face_lattice_factor F:**
  with `face_lattice adaptive`, a face quad is refined while it is longer
  than F x h, and the sampler keeps POI_EDGE_BUFFER x F x h from the face
  vertices. The default 1.5 gives face edges about as long as the tet
  edges inside (F 1, the first adaptive faces: about twice as fine); the
  gap grows with F, which keeps the Voronoi points of the tets on the
  faces inside the box. On the ANALOG fracture network (a 5,979 x 4,098 x
  935 m box): 156,675 vertices instead of 216,527, still no negative
  coupling coefficients.

- **dump / control_volume / ... / exclude, imt [imt ...]:** the vertices
  of those materials (the ghost generators of a conforming Voronoi mesh)
  are left out of the .stor, .uge and TOUGH files; the control volumes
  and coefficients are computed on the whole mesh first, so the model's
  boundary vertices keep their conforming volumes. The ParaView files
  (paraview, root) leave them out too: ROOT_cells.vtu holds the model's
  cells only.

- **dump / fehm / ... / exclude, imt [imt ...]** (and **dump / stor**):
  the complete FEHM file set for a conforming Voronoi mesh without its
  ghost generators, in one command. The .stor as dump / control_volume
  exclude writes it; the .fehmn and the material, interface and
  multi-material zones for the kept vertices, numbered as in the .stor;
  the outside zones and areas from the faces the model shares with the
  ghosts (each face to the side its normal points to most; each side
  adds up to its area).

- **dump / vtu** (and **dump / file.vtu**): writes a mesh object as a
  VTK XML file (.vtu) for ParaView: every cell type, hybrid meshes,
  vertices alone (a point cell each), integer, real and vector
  attributes. Binary by default; `vtu_format, ascii` for text.
  `vertex_att, off` and `cell_att, off` leave the attributes out. The
  arrays vertex and cell hold LaGriT's numbers, which count from 1
  (ParaView's count from 0). For 6,000,000 tets the binary file is 276
  MB, against 680 MB for dump / avs, and is written about 15 times
  faster. See [DUMP](../docs/commands/DUMP2.md#vtu). New suite
  test_dump_vtu.

- **read / vtu** (and **read / file.vtu**): reads a .vtu file, written
  by dump / vtu or by ParaView, into a new or empty mesh object: all
  cell types, hybrid meshes, integer, real and vector attributes; ascii,
  binary and appended data (not compressed). dump / vtu, read / vtu and
  dump / vtu again gives the same file byte for byte. Polygons and
  polyhedra (Voronoi cells) are an ERROR. A binary file of 6,000,000
  tets is read in 3.5 s, against 12 s for the AVS file. See
  [read / vtu](../docs/read_vtu.md). New suite test_read_vtu.

- **exclude checks** (dump / control_volume, dump / fehm, dump / stor,
  cv_dual -exclude): nothing is written if a kept vertex is on the
  outside of the mesh (the excluded materials do not surround the model;
  `exclude_force` writes anyway); the faces shared with the excluded
  vertices are listed as pieces, each with its area, and a piece that is
  not closed gives a WARNING (a planned hole with its own ghosts: two
  closed pieces). The kept volume is reported.

- **hfield** (new command): a named spacing h built from a few sources,
  for createpts / poisson_disk without a control file. `near, mo` (a
  point set, lines, a surface or a DFN) and `inside, surface / mo` (a
  closed surface, inside against its normals as for region / lt, by
  the same k-D tree test; or a closed polygon in 2D), each with h_value or
  h_attribute (for example edge_lengths_mean) x h_factor, h_band and
  h_growth; h = min(h_ceiling, max(h_floor, the smallest h_i)), so h
  can never grow faster than h_growth. h_attribute is linear between
  the source's vertices, and h is the smallest over all points p of the
  source of H(p) + h_growth x the distance to p: an attribute steeper
  than h_growth is held to h_growth (h took the nearest vertex's value
  before, and jumped where that vertex changed). Actions create, add, list, eval
  (h at the vertices of any mesh object), dump (a lattice for ParaView)
  and delete. createpts / poisson_disk takes `hfield, hf_name` where
  the control file goes, in 2D and 3D, with every h_lookup and
  face_lattice option; a control file that sets the same h gives the
  same mesh. h_floor below h_spacing_scalar: a WARNING. The commands
  hfield runs inside write nothing (hfield writes its own summary and
  ERRORs). See
  [HFIELD](../docs/commands/HFIELD.md). Test: test_hfield.

- **Manual page [REFINE Examples](../docs/commands/REFINE_examples.md):** six
  complete input files to copy and run, at real places: an outline to a
  triangle mesh (San Francisco Bay), a field (Cape Cod), wells and a thin
  layer (Albuquerque), a quadtree along a river (Rio Grande), an octree at a
  surface (Pajarito fault), an ore body in tets (Bingham Canyon). Each ends
  with a Delaunay mesh and its Voronoi cells. New suite test_refine_examples
  runs them from the page.

### Fixes

- **createpts / conforming_voronoi stopped on rough and steep surfaces** that
  are closed and that `compute / plc_check` calls GOOD, a cone of 28 triangles
  for example, with "parts of mo_plc touch or cross without a common vertex".
  The size of a ball is limited by the nearest other surface, and a triangle at
  the same place, turned by more than 50 degrees, was taken for one, 0 away.
  The triangle that the ball is on no longer counts, and a vertex gets a ball
  where a triangle on its other side would limit the balls beside it. Meshes
  that worked before are the same, or nearly. New suite test_cvor_rough.
- **createpts / conforming_voronoi, a cell that sticks out of a rough
  surface:** the balls could leave a hole in the surface beside a feature line,
  mostly less than 1% of a ball wide. The vertices around it were missing, or
  all on one side, and a cell stuck out there. In three of four meshes of a
  statue the worst face was off by 104% to 167% of its cell's size. Now LaGriT
  looks at every point where two balls cross on the surface: if no third ball
  covers it, it is the corner of a hole, however small, and gets a ball. The
  worst face is off by 22% to 29% in all four. This takes about 5% longer.
  Models with flat surfaces had no such holes, and their meshes are the same as
  before.
- **connect in 2D left vertices out where triangles are very small:** a new
  triangle was refused if its area was under a limit that comes from the size
  of the whole mesh. In a conforming Voronoi mesh with an angle under about 1
  degree thousands of vertices could be left out, and trying them again took
  most of the time. In a coordinate plane a triangle is refused now only if it
  is turned the wrong way, tested exactly. A box with 12 spikes, the last one
  0.1 degrees: all 145,691 vertices in 7 s; before, 8,225 were left out after
  32 s.
- **connect in 2D, one vertex that replaces many triangles at once** (many
  vertices on a circle and one inside): with more than 1152 triangles tested
  LaGriT stopped (`MMVERIFY: Array epilog overwritten`), and with more than 64
  new ones the areas of the others were wrong, so that the vertex was refused
  at first. Both are fixed. New cases in test_connect_2d.
- **connect in 2D, vertices at the same place as another:** connect still leaves
  them out, and prints one list of the first ten, not three lists and a line
  each time one is tried. `mode / verbose / on` prints all of it.
- **createpts / conforming_voronoi: the message where it stops.** It said "touch
  or cross without a common vertex" also where nothing touches and a cell would
  only be too small, and named no triangles. Now there are two messages: two
  parts of the surfaces touch or cross, or a place is too narrow for the size of
  the model. Both give the numbers of the two triangles (2D: line cells) and the
  place; the second also how far apart they are. Whether two triangles touch or
  cross is decided exactly (src/lg_tri_cross.c).
- **addmesh / delete**. Cells of mesh1 were left that overlap mesh2, when only
  their edges or faces cut through it: a few in most meshes, all of them for a
  small turned hex in coarse hexes. They are removed now. Results without such
  cells are the same.

  LaGriT could stop with "Array storage was corrupted" when mesh2 was small,
  for example a surface of four quads. The search for the cell that holds a
  point wrote past the end of a list; `doping` and other commands that
  interpolate use it, too.
- **cmo / addatt / mo / keyword / att_name, an attribute that exists
  already:** it must have the type, rank and length that the keyword
  makes. If not, an ERROR gives both, and nothing is made or changed.
  Before, cell values went past the end of a vertex attribute on a tet or
  triangle mesh (volume, area, area_normal, ang_*, voronoi, median: a
  crash, or memory overwritten), minnode and maxnode crashed on another
  type, and other keywords wrote wrong values with no message. The usual
  cause is `cmo / addatt / mo / vol` with no length, which makes a vertex
  attribute, and then `volume / vol`: give the length nelements, or leave
  the first command out. The sources of scalar and vector are checked too.
- **cmo / addatt / voronoi_varea** again on the same attributes: the new
  areas, not added to the old ones.
- **cmo / addatt / synth_normal_area, synth_normal_angle:** these keywords
  did nothing. They now fill x_n_norm, y_n_norm, z_n_norm. The reference
  of level01 cmo_addatt_normals had the wrong area weighted normals (those
  of synth_normal) and is corrected. avgnodes, sumnodes, minnodes and
  maxnodes made an attribute and left it 0; they now work as avgnode,
  sumnode, minnode and maxnode. See
  [cmo / addatt](../docs/commands/cmo/cmo_addatt.md). Suite
  test_attributes, decks at11 to at13.

- **refine:** every method, refine type and mesh type was compared with
  the manual on small meshes (new suite test_refine). Fixed:
    - triangles, `element` on part of a mesh: triangles that overlapped;
    - `edge`, `face`, `faceedge` and `tetedge` with a pset: each edge or
      face is tested against the set (all of its vertices, or at least
      one with inclusive). **Some decks now refine fewer edges**: before,
      an edge outside the set was refined if its cell had another edge in
      the set; and `face` with a pset that is a surface, which refined
      nothing, now refines the faces on it;
    - `maxsize / face` on triangles: all three edges, not one;
    - `aspect / face`: the right faces. `lambda / element` and `face`:
      the right gradient, the same result for any unit of length;
    - `itp1` and `icr1` of the new vertices (tets with `face`, triangles
      with `element`), and after settets the new vertices on an interface
      are split;
    - `roughness` on a sheet: the pset, not vertices 1 to N;
    - `addpts` with `face` or `edge`: a vertex that is already there is
      not added again (flat cells);
    - crashes and memory overruns: `aspect`, `lambda`, `cel` and `spawn`
      on triangles, `edge_list` on triangles, refine2d on other meshes.
      `aspect`, `lambda` and `cel` now work on triangles.
- **refine / edge on triangles** (and rivara, faceedge, tetedge): a triangle
  with two or three new vertices is cut more than once, and the piece that
  holds the next vertex was looked for by position, with a tolerance. On
  triangles of very different sizes the wrong piece was often taken:
  vertices were lost ("Bad Point in tet") and triangles overlapped. The
  piece is now found from the two ends of the edge.
- **refine says when it does nothing:** one line, `refine: did nothing,
  ...`, or `ERROR refine: did nothing, ...` for a command that cannot be
  carried out (an unknown method or type, one that does not go with the
  mesh). Two of these did something before: **a cell attribute as the
  field**, as in `refine / constant / itetclr / ...` (its values were
  read by vertex number; the manual's own amr example, now with imt1),
  and an amr number that means nothing (`amr 7` lost every hex).
  See [REFINE](../docs/commands/REFINE.md).
- **Negative coefficients from nearly co-spherical vertices** (dump /
  control_volume, dump / fehm, dump / stor, cv_dual): the seeds of a
  conforming Voronoi mesh are co-spherical only to the last bits of
  their coordinates, and their faces come out tiny but real, about half
  negative (2680 to 20396 wrong-sign connections in each Pecos Slope
  subset's .stor, all at most 1.2e-10 of the faces around them, half of
  them above zero_tol d²). A connection is now also zero-area when
  \|A\| <= 5e-10 of the smaller of its two vertices' largest face, always:
  those .stor files have no negative coefficient, and no vertex's total
  changes by more than 5e-10 of its largest. A real negative face is
  large against its neighbors and still counted.
- **compress (.stor)**: values are equal within 1e-14 of the larger of
  the two, not of the largest in the file. A mesh with huge faces (the
  hull of a conforming mesh's ghosts, to 1e12) made every value within
  1e-2 of the next one equal, and turned the signs of tiny ones.
- **The negatives report with exclude**: the summary counts the whole
  mesh; two lines now give the negative coefficients and volumes
  written and not written (on a conforming Voronoi mesh the not-written
  ones are on the hull of the ghosts). With no negative coefficient,
  ROOT_negative.vtu is not written, and one an earlier run left is
  removed.

- **hextotet / 5** (and grid2grid / hextotet5): every hex is now visited
  once; 64,000 hexes took 10 s and take 0.3 s, 1,000,000 take 6 s
  (before, not done after 9 minutes). The tets of neighboring hexes now
  match for any vertex numbering of the hexes, and in every separate
  piece of the mesh; before, two separate blocks or hexes numbered in
  different ways gave tets that did not match or did not fill the mesh.
  With rmvolume the distance for two faces to count as the same is 1e-6
  of the longest edge, as for its vertices. A WARNING where 5 tets
  cannot match (an odd ring of hexes around a hole). For an ordinary
  brick mesh the tets are the same as before. test_hextotet has 4 new
  decks.

- **extract / surfmesh with more than 10,000 different pairs of colors**
  (itetclr on the two sides of a face; every tet its own color, for
  example) wrote past the end of a fixed array, into the memory of other
  commands: a later improve_tets crashed. The array now has the size
  that the mesh needs, and a pair is found with a hash table instead of
  a search of the whole list. Two pairs could also get the same facecol
  when a color was above 32,767; each pair now has its own. test_extract_surfmesh
  es05.

- **math:** wrong results without a message, now right: an integer sink
  with two real operands (plus, minus and times used the second operand
  twice), a real sink with two integer operands (divide multiplied),
  floor and ceiling into another attribute than the source (only the
  values beyond the limit were written; every value is now). math on an
  attribute of one value (REAL, INT) said "no attribute" since the fix
  for imt; it works again. An unknown operation, modulo of reals, a
  source shorter than the range and an array into one value are one
  ERROR each, and the sink is not changed; divide by zero is one WARNING
  with the count (it was a line for every vertex).

- **math / integrate** into a one-value attribute of type VDOUBLE or VINT
  wrote past the end of the array and stopped LaGriT; into an integer
  cell attribute it wrote reals.

- **cmo / addatt / minnode and maxnode** of a real attribute gave wrong
  values (they were compared with a variable that was never set).
  **xyz_rtp**: the default names are c_r, c_phi, c_theta, the order in
  which the values are stored (it made c_z); the manual gives this order.

- **interpolate:** an unknown option, such as a misspelled tiemax, is an
  ERROR; it was taken as a function and ignored. The manual says what
  the functions do: log and asinh are stored by voronoi and map.

  New suite test_attributes: 10 decks.

- **stack / layers**, **stack / fill**. For input that worked before, the
  elevations and cells are the same.

  **The material number of the command always sets itetclr.** A surface file
  with an itetclr other than 1 or 2 gave its layer that value plus the largest
  number of the command. Without numbers the cells keep the itetclr of the
  files, as before; the list on the screen shows it now.

  **Surfaces that do not fit stop with an ERROR that says why**: another number
  of vertices or cells, other x and y, other cells, triangles and quads mixed.
  Different x and y were not reported. No stack is made then, and the
  current mesh object does not change.

  *Fixed:* `buffer` with two surfaces, or with two or more surfaces above the
  one of `trunc`, wrote over memory; a file name that begins with trunc, ref,
  buf or noint was taken for an option, and the surface was lost; `buffer`
  without a distance used an unset number; `flip` broke quads; surfaces whose
  cells begin at another vertex or go the other way around gave twisted prisms;
  the mesh objects def1, def2, cmonxt and cmoprev of the user were in the way
  or lost; refinement layers and the box had only 7 digits; `stack / fill` of
  a mesh that is no stack stopped LaGriT.

  *Words that did not work* give an ERROR: `refine`, `layerclr`, `nointerface`,
  and `tet`, `stratclr`, `surfclr` of `stack / fill`. `move` 1, 2, 3 is in the
  manual now; other values, which could move the top, give an ERROR.

- **dump / lagrit**, **read / lagrit**. A file with one mesh object was read as
  empty by `read / lagrit / file`; a file with several, read with a name, gave
  only the first; `read / file.lg` was refused. All mesh objects are read now,
  and LaGriT finds out if the file is ascii or binary. A binary file with
  surfaces but no region could not be read; files written before can be read
  now, too. `dump / lagrit` of a mesh object that does not exist never ended. A
  file that is no lagrit file, or not complete, gives an ERROR; it stopped
  LaGriT.

  **Ascii files have 17 digits, 13 before**: a restart from an ascii file now
  gives the same results, to the last bit, as going on without one. Files
  written before can be read. LaGriT V3.4.0 and older can not read the new
  ascii files; they can read the new binary files.

  *Fixed:* with more than one geometry the file could not be read, if the
  current geometry was not the last one; a file with more surfaces, regions or
  geometries than the run had wrote over memory; a mesh object with fewer
  attributes than others, like that of a sheet surface, came back with
  attributes of the wrong length; after a restart the geometry of the mesh
  object was not always the current one; ascii files had `****` for a time of ten
  million or more, for negative integers of ten digits as attributes, and for
  integers of 16 digits, and could not be read; a small time was lost.

  The manual pages [STACK](../docs/commands/STACK.md), with a figure, and
  [read / lagrit](../docs/read_lagrit.md) are rewritten. New suites test_stack
  and test_lagrit_file.

- **dump / stl**. The first line of the file began with a blank; programs that
  look for `solid` at the start took the file for a binary one. Quads were
  written as facets with four vertices, which no program reads: they give an
  ERROR now, and so do other cells, a mesh object without triangles, and
  coordinates that are no numbers. LaGriT went on after an ERROR as if the file
  was written. A triangle without area had the normal NaN.

  A WARNING tells if the surface is not the outside of a solid: not closed,
  more than two triangles at an edge, opposite normals, or normals that point
  inwards. New: the short form `dump / file.stl`.

  The manual page [DUMP](../docs/commands/DUMP2.md#stl) describes this. New
  suite test_stl.

- **addmesh**. Input files that use `add`, `match` or `append` can give
  other results than before.

  **add refines as the manual says.** One edge was refined in each pass, and
  without `refine_factor` it could go on forever: a distance was declared as
  an integer (since V3.006, 2012). Now all edges of the tets on the border of
  mesh2 are refined, so meshes get larger, and the default stops at a ratio
  of 5 or when a pass brings no progress. `polygon.inp` had the coordinates
  0 0 0 for all vertices, for the same reason.

  **match keeps the shape of mesh2.** It moves, turns and scales it as a rigid
  body; it was right only for a move or a turn about the z axis. mesh2 itself
  is no longer moved. 18 whole numbers are now read as coordinates.

  **append** adds the larger of the largest `imt` and the largest `itetclr` of
  mesh1 to those of mesh2, so that no material number is used twice; it was
  the largest `imt`.

  *Meshes that were lost or wrong:* `merge / a / a / b` lost `a` when it had
  vertices and no cells, and so did `merge / a / a / a`; an empty mesh1 gave no
  mesh3; with mesh3 existing and mesh2 not, mesh3 was mesh1 twice, now it is
  mesh3 + mesh1; attributes with more than one value for each vertex or cell
  were copied only in part; an existing mesh3 kept its psets and eltsets, with
  the wrong members. A second `delete` in one run stopped LaGriT.

  *Options that did not work:* `excavate / connect` did nothing, and
  `excavate / bfs` removed nothing; `pyramid` gave its pyramids the `itetclr` 0
  and could give the new vertices a wrong `imt`; `amr` set `itetkid` to the last
  child, not the first; `reflect` took the current mesh, not the one named,
  deleted it, and stopped LaGriT on anything but tets.

  mesh1 and mesh2 are no longer changed: `add`, `delete` and `pyramid` changed
  the point types of mesh2, `excavate` added attributes to it. No internal
  mesh objects are left behind (`cmod`, `-dual_mo-`, one with the name of the
  pset). mesh3 is always the current mesh object afterwards. Input that can
  not be used now gives an ERROR, before anything is made or changed.

  `excavate` takes a 2D mesh1 (triangles or quads) as before, for example to
  make room for lines in a flat mesh, as dfnWorks does for each fracture;
  only `connect` needs a 3D mesh1. test_addmesh, deck am14.

  The manual page [ADDMESH](../docs/commands/ADDMESH.md) has the rules for
  names, sets and attributes, `reflect`, and figures. The demo
  [addmesh / amr](../docs/demos/description2_amr.md) is new, with an input
  file that needs no other files. New suite test_addmesh.

- **pset, eltset, rmpoint**. Input files that relied on the old behavior
  can give other results: check those that use a set name again, or `not`
  with one set.

  **A name used again now always starts from an empty set**, in every form
  of **pset** and **eltset**. `eltset` with `volume`, `aspect`, `region` and
  `mregion` added the cells to the old ones; `pset / geom` that found
  nothing, and most commands that ended with an ERROR, left the old members
  in the set. Use `union` to add to a set.

  **not with one set damaged other sets**, without a message: when the name
  was already there, or took the place of a deleted set, all vertices (all
  cells) were put into every set made after it. Now it changes its own set
  only.

  **eltset holds 64 sets**, as pset does; it was 32. The 65th is refused by
  both with the same ERROR, which says how to make room; eltset said that
  the name does not exist. `dump / exodusII` writes all 64 of both.

  Other fixes. *pset:* `pset / name / list` lists the vertices, as the
  manual says, not only the names; `mregion` without a range takes all
  vertices, as region does, and is no longer empty; an integer attribute can
  be compared with 120.5; `attribute / imd / 1,0,0 / eq / name` works; after
  `geom` that finds nothing while `coordsys` is on, the mesh is no longer
  left in the local coordinates. *eltset:* a real attribute compared with 3
  and an integer one with 3. gave wrong sets; now both can be written either
  way; `neq` works for every option; `itetclr / eq / name` finds the material
  of an mregion; a wrong read of memory with `inclusive / 1,8,1` is gone.
  *rmpoint:* `element / 5 5` removed two cells, now one; `womesh` did
  nothing, now it marks the vertices that no cell uses; `sparse` crashed on
  anything but tets and is now refused.

  Unknown words, attributes that do not exist or that belong to vertices
  when cells are needed (and the other way around) now give an ERROR; before,
  most gave an empty or a wrong set without a message.

  The manual pages [PSET](../docs/commands/PSET.md),
  [ELTSET](../docs/commands/ELTSET2.md) and
  [RMPOINT](../docs/commands/RMPOINT.md) have these rules and limits, and the
  options that were missing (pset / materials, rmpoint / sparse); they now say
  that rmpoint removes cells at once, and that compress keeps the order of the
  vertices. New suite test_sets.

- **rotatept, rotateln, trans, scale, coordsys, rm**. Input files that
  use these forms can give another mesh than before:
  - **rotatept with theta other than 0** is a true rotation now: by
    theta about the y direction (+z toward +x), then by phi about the z
    direction, both through the center. Before, every vertex was moved
    away from the z axis in its own direction and the mesh changed its
    shape. For theta = 0 nothing changed. The manual page has figures.
  - **rotateln**: a vertex just beside the end of the line reversed the
    angle for all vertices after it, so the line had to be longer than
    the mesh. The two points may now be anywhere on the line. If they
    are the same there is an ERROR.
  - **trans / original** goes back to where the mesh was at the first
    zero or center, however many times it was moved since; before, only
    the last move was undone, also a plain one. A plain trans no longer
    adds the attribute transauto.
  - **trans / center** moves a flat mesh to 0 in the flat direction too.
  - **scale / absolute** with rtz and rtp adds the angles in degrees;
    before, in radians. An unknown option is an ERROR.
  - **coordsys**: createpts / brick ignored the local system, and quadxy
    and quadxyz put only their first vertices in it. Three points on one
    line made all coordinates NaN; now there is an ERROR, and one for an
    unknown option.
  - **rm / xyz** removes the vertices on the faces of the box too, and
    round-off does not decide any more (also for rtz and rtp).
  - cmo / DELATT read a little past the end of its lists.

  New suite test_transform: 9 decks.

- **Format of the manual**: tables have space between the columns and
  headings that line up with the entries. About 80 links and pictures
  that pointed to the wrong folder work again (most of them on the
  publications page and in the tutorial on points in regions).
  Headings, bold text, tables and input files that were shown with
  stray stars, brackets or backslashes are readable, among them
  filter, filter / element, read / sheetij, metis and the complete
  input of the tetrahedral mesh tutorial, which can be copied and run.
  Nothing in the code changed.

- **extract / plane, isosurf, intrface, intrfac2**:
  - **The normals of plane and isosurf point the other way than
    before**: along the normal of the plane, and toward increasing
    values of the field, as the manual says and by the right-hand rule.
    An input file that uses the direction of such a surface, for example
    with extrude or offsetsurf, now goes the other way; turn the normal
    of the plane around to get the old surface.
  - plane and isosurf had holes and wrong areas with pyramids, with
    hexes when the surface went through vertices, and where cells of
    different types meet. Every cell is now cut by following its faces,
    so that neighbors agree. The surfaces of tets are the same as before,
    but their vertices and cells are in another order; on the other
    types a cut with 5 or 6 sides may be split into other triangles.
  - isosurf of a field that goes up and down from vertex to vertex
    stopped LaGriT or crashed (too little memory). The memory needed is
    now counted first; above 4 GB there is an ERROR.
  - Every vertex was compared with all others: a plane of 160,801
    vertices took 31 s, now 1 s, and one of 1,002,001 vertices 2 s.
  - isosurf of a vector used only its last component, and an attribute
    of the cells was read as if it had a value per vertex. Both are
    refused now, with an ERROR; so are a 2D mesh as input and the same
    name for input and output.
  - intrface and intrfac2 stopped LaGriT or crashed on hexes, prisms,
    pyramids and mixed meshes (memory overwritten).
  - Manual: abcd is a x + b y + c z + d = 0; plane and isosurf ignore
    the selection 1,0,0.

  New suite test_extract: 13 decks.

- **extract / surfmesh of a 2D mesh in the x-z or y-z plane** (GitHub
  #4) set z to 0 on the boundary lines; all three coordinates are now
  copied. New suite test_extract_surfmesh.

- **perturb, extract / isosurface and shtgtsfp** gave their temporary
  arrays a memory partition whose name was never set (in perturb the
  line was commented out), so the release at the end could free the
  wrong arrays: level01/createpts_filter (perturb) crashed on one
  GitHub runner. Each sets its name now; valgrind is clean on that
  deck.

- **connect with an interface surface (intrface) on a mesh object with
  no constraint table** crashed (a segmentation fault in
  multi_material.f): when setpts had found no vertices on constrained
  surfaces, the mesh object had no icontab, ncon50 or nconbnd, and the
  first interface vertex was written to address 0. connect (3D and 2D)
  now adds the three attributes when it needs them, and keeps ncon50
  equal to icontab's length as the table grows. The createpts / amr
  demo of the docs (test_createpts cp53) now runs; meshes that already
  had the table are unchanged. The icontab table is described in the
  Mesh Object page.

- **cmo / addatt / edge_lengths_min, _max, _mean on a mesh object with
  no nodes or no cells:** an ERROR and LaGriT goes on; it crashed
  (segmentation fault). The same for edge_connections and
  node_num_diff, which share the code.

- **recon after an interface (intradd.f):** when intradd added the
  interface vertices, the mesh object could be moved in memory, but
  only the vertex arrays were looked up again; the loop that fixes the
  cell connectivity then read and wrote the old, freed arrays. The
  result happened to be right on most machines (level01/recon1 failed
  only under valgrind). The cell arrays are now looked up again too.

- **Whole numbers written as reals** (`3.`, `3.0`, `1e1`) where a
  command reads an integer are now read as that integer; they were read
  as 0, without a message. `quadxy / 3. 3. / ...` made no points;
  `createpts / brick / xyz / 3,2,1e1 / ...` crashed (segmentation
  fault); createpts / brick's flags `1.,1.,1.` meant 0 (cell centers),
  not 1. This changes the output of a deck that relied on the old
  reading: of LaGriT's tests only level01/surface did (its brick flags
  `1.,1.,1.`), and its reference output is updated (the brick now
  fills the box given: volume 1.5e6, was 4.5e5). Other values (`2.5`) are read
  as before. A token's type is unchanged, so a command that checks for
  an integer still refuses `3.`.

- **Numbers set with define** were read as 0 where a command reads the
  other kind: an integer define where a real is read (a user's
  `define / POI_ZMIN / -426` as a createpts / brick / xyz box corner put
  every vertex at z = 0), and a whole number written as a real where
  an integer is read (`define / nx / 3.` as a point count: a crash, as
  for a typed `3.` before #370). A define is now read as its value typed in its place:
  both the integer and the real are set, as the parser does for a
  number in the command. Writing the value with a decimal point
  (`-426.0`) avoided it in earlier versions.

- **intersect:** marking the interface vertices of the new line mesh
  object compared the colors of its cells using the first input mesh
  object's color array, and cleared constraints using that mesh
  object's vertex count and icr1. With more line cells than input
  cells it read past the array, and vertices could be marked as
  interface (itp1 2) at random; level01/intersect had 48 of them on
  a line mesh object of one color. The new mesh object's own colors
  and vertices are used now; the input mesh objects are not touched.

- **read / avs: a cell vertex number past the last vertex** (GitHub
  #176) corrupted memory (MMVERIFY "Array epilog overwritten", then a
  crash or wrong cells); it is now an ERROR naming the cell and the
  range of vertex numbers, and nothing is read. A file that does not
  exist (GitHub #112) is an ERROR too, where it was a message and two
  WARNINGs.

- **icharlnf and icharln** (the length of a word, used by most
  commands) read one character past the end of a word that fills its
  whole length (valgrind, read / avs closing its file). The loops now
  stop at the end; the lengths are unchanged.

- **createpts / poisson_disk / 3d_box with the edge buffer on**
  (`IF_POI_EDGE_BUFFER` 1, the default): the lattice of vertices on the
  six box faces is now made face by face. It was made by building a hex
  brick over the whole box at `h_spacing_scalar` and keeping its outside
  vertices, so memory grew with the box volume / `h_spacing_scalar`
  cubed, whatever the h field: a 24 x 24 x 14 box with
  `h_spacing_scalar` 0.05 (65 million brick vertices) ran out of memory
  at 6 GB after the sampling had finished. Now it needs 324 MB and
  2.5 s. The face vertices, their order and their itp1 are the same as
  before, bit for bit.

- **dump / coord and dump / fehm on a quad mesh** (GitHub #289): the
  .fehmn file's elem list was empty; it now lists the quads, 4 vertices
  each, counterclockwise as the triangles. For cells the elem list does
  not take (prisms, pyramids, lines, a hybrid mesh) a WARNING now says
  that no elem list was written. New suite test_dump_coord.

- **cmo / delatt and cmo / DELATT with -all-** (GitHub #163, #108)
  said "Attribute does not exist: -all-". Now `delatt / mo / -all-`
  deletes every temporary attribute and keeps the permanent and
  standard ones; `DELATT / mo / -all-` deletes every attribute but the
  standard ones (those cmo / create makes).
- **Unset values found by valgrind** (a run of every suite and
  level01); each could change a result from one machine to another:
  - **connect** sized its material bit list from a count of the
    materials that started from a variable never set. The list is
    indexed by the imt value (32 materials a block), so it is now
    sized from the largest imt (or material region number); imt
    values above 32 that are not all used can no longer write past
    it. The meshes are unchanged.
  - **createpts / poisson_disk in 2D** looked up the neighbor grid
    for the boundary points before the grid existed; those values
    were always replaced. The lookup is gone; the points are
    unchanged.
  - **dump / avs of a character attribute** (VCHAR) left the length
    of the line unset; the line was right only because of what the
    previous call left on the stack.
  - **crush_thin_tets** (refine_face_add.f) tested a counter that was
    never set to 0 before running settets / parents.
  - **cmo / addatt from inside LaGriT** (geniee) looked for -def- in
    the text of the value token, which the caller had not set; it is
    looked at now only when that token is a word.
  - **stack / fill with trunc** used the truncating file number
    before it was set; trunc without a number now means the top
    file, before it is first used (as the code meant).
  - **recon** (fnd2to3i.f) compared a vertex's material from an array
    left unset when the vertex is not on an interface; it compares
    the vertex's own material now.
  - **connect's list of vertices it could not connect** printed imt1
    through an old pointer after the mesh object had grown.
  - **cv_dual's option line** (dump / control_volume, stor, fehm)
    built its lines in an 80-character buffer: an option longer than
    that (a long file name) was printed with stack garbage. The
    buffer holds the longest option now.
  - **createpts / poisson_disk** read mesh object names past their
    end (snprintf on a Fortran string); they are copied by hand.
  - **cmo_get_stdptrs** tested the wrong error code after jtet.
  - **extract / surfmesh without a mode word** passed the mode
    unset; it means all surfaces, as documented.

- **connect with imt values above 32:** connect's material bit list
  (32 materials a block, indexed by the imt value) was too short, so
  imt 40 was written past it (MMVERIFY, no mesh; fixed above), and
  connect's interface pass (multi_material) took the number of blocks
  from the last vertex's imt, not the largest, so it never looked at
  the blocks above. Both use the largest imt now. New cases od01 and
  od02 in test_connect_options.

- **dump / avs with a character attribute (VCHAR)** listed it in the
  header with no values, so read / avs could not read the file back.
  Only integer and real attributes are listed now, as only they are
  written. level01/addmesh_append's reference and file change: 9
  vertex attributes, not 10. New case ak16 in test_avs_io.

- **cmo / status of a deleted mesh object** (GitHub #159) said the
  current mesh object does not exist; it names the one asked for.
- **infile (and input) of a file that does not exist** made an empty
  file of that name, read it, and said only "WARNING: ... ends without
  finish". It is an ERROR naming the file now; nothing is read and
  LaGriT goes on. New case il13 in test_input_lines.

- **createpts / poisson_disk with a control file that does not exist**
  ran infile of nothing, went on with an h field never set, and
  corrupted memory (MMVERIFY "Array storage was corrupted"). It stops
  with an ERROR before it makes anything now. New case err36 in
  test_poisson_command_errors.

- **math with imt** (GitHub #31) stopped LaGriT with a segmentation
  fault; imt, itp, icr and isn now name imt1, itp1, icr1 and isn1, and
  an attribute that does not exist is an ERROR.
- **Reads past the end of an array, or of element 0** (a search of the
  Fortran sources after the valgrind fixes): a test such as
  `i.le.n .and. a(i).eq.x` may evaluate both sides, so `a(n+1)` (or
  `a(0)`) was read. The array is read only when the index is valid now
  (the results are the same when it is): popcomponents (11 loops),
  neighbor_recolor and dump_recolor (the color lists; a dump type of
  fewer than 5 characters), loop (`loop_end` searched from column 1,
  not -1), stack / fill and read_trilayers (the bead above a pile),
  read / avs (a line of 1024 characters), extract / surfmesh,
  findface, fndface2, cycle_lg, resetpts, try2to0, try2to0b, intradd's
  check of the cell vertices, and dump_multi_mat_con.

- **cmo / setatt with a word for a number** (GitHub #55), such as an
  undefined define name, set the attribute to garbage (6.95e-310); it
  is an ERROR and nothing is set. New suite test_cmo_commands.

- **dump / control_volume / paraview (and cv_dual -paraview), 2D:** a
  polygon's `material` in `root_cells.vtu` is now its vertex's imt1, as
  for polyhedra and as in the .stor and zone files; it was the itetclr
  of one triangle around the vertex, wrong on a material interface
  (81 of 1124 cells in one conforming mesh with a lens) and 0 where
  itetclr was not set. The triangles' color is now the new cell field
  `itetclr`: in a fracture network, color the polygons by `itetclr` to
  see the fractures (a vertex on an intersection has one polygon per
  fracture, each with that vertex's one imt1).

- **File names up to 132 characters.** A token is kept with 32
  characters, and every file name was cut to 32 without a message (a
  WARNING since V3.4.0), so a longer name wrote or read a different
  file. A command that takes a file name now uses it in full, up to 132
  characters: read and dump (every format, and their short forms),
  dump / control_volume, infile and input, cmo / readatt, pset / write,
  eltset / write, gcolor, massage, read / sheetij and read / gocad. The
  gmv writer read past its 80-character name buffer; dump / stl and
  dump / coord failed on long names. The WARNING for a long token now
  comes after its command, and only for a token the command used cut (a
  mesh object or attribute name, a define's value, a file name over 132
  characters). A define still keeps 32 characters of its value. New
  suite test_long_names.

- **createpts / poisson_disk: its control file and octree_dump file
  names up to 132 characters**, as other file names since the change
  above; they were cut to 32 (a control file not found, an octree
  written under a cut name). New case ln07 in test_long_names.

- **A command no longer reads the values of the previous command.**
  The integer and real value of every token place is now cleared
  before each command is parsed. cmo / addatt took its default value
  from the 11th token even when the command had fewer, so a new
  attribute could get the previous command's value there; after #370
  (whole numbers written as reals), `cmo / addatt / mo / a / vint /
  scalar / nnodes` after a command with `1.` as its 11th token made
  `a` all 1 instead of 0. cmo / addatt now reads its default only when
  the command gives one. level01/stack_layers' reference shows the
  default of layertyp as 0 (it was the 1 of the stack command).

- **dump / control_volume / paraview (and cv_dual -paraview), 3D: a
  crash** (segmentation fault) at a vertex with more than 682 tets
  around it, as at the center of seeds on a sphere (a lens in a
  conforming Voronoi mesh). The buffers of one cell had a fixed size;
  they are now sized from the mesh, and no face is cut short. The .stor
  and FEHM files were not affected. The points of a cell's faces are
  kept one after another in one buffer, so its size grows only with the
  most tets at a vertex (a cylinder with 2000 points per ring: about
  1 MB, where a buffer of faces x points would need 4.6 GB).

- **Docs: control-file lines.** The createpts / poisson_disk page said
  that LaGriT drops the characters of a control-file line past column 80
  without a warning. Since V3.4.0 a line, in a deck or a control file,
  can be up to 1024 characters; the page now says so (and three test
  comments that said the same).

- **An input that ends without finish** (GitHub #22) gave "unexpected
  eof-command ignored" again and again, then "STOP maximum number hit,
  code aborting". Now a WARNING says finish is assumed: LaGriT goes
  back to the input that read the file, or stops as after finish.
- **2D connect's enclosing triangle** (GitHub #67) was printed with
  negative numbers run together; each number now has a blank before
  it, as in 3D.
- **refine (refine_tet_add.f)** kept epsilonl in an integer variable
  (GitHub #242); it is a real now. (It worked only because both take 8
  bytes.)

- **cv_dual (dump / control_volume, dump / fehm, dump / stor) on a
  mesh from connect / exact with points on common spheres:** tets flat
  to round-off had their circumcenter from round-off (in double
  precision), and cv_dual stopped at its Delaunay check (delta/L of
  -0.8 on a mesh that is exactly Delaunay). connect / exact makes such
  tets wherever four points lie on a circle, as two pairs of mirror
  images always do (the seeds of a conforming Voronoi mesh). A nearly
  flat tet (determinant within 1e-6 of its size) now has its
  circumcenter computed in double-double arithmetic from the
  coordinates as stored, which gives the true center to round-off; a
  tet coplanar even then takes the center of its circle and its facets
  count as ties. Other meshes are unchanged.

- **cv_dual on tets flat to round-off** (dump / control_volume, dump /
  fehm, dump / stor): on the seeds of a conforming Voronoi mesh (mirror
  images across two box walls and a 45 degree plane), connect / exact
  made tets of volume about 1e-17 of their size that are positive in
  exact arithmetic, but cv_dual's mesh check found 5 of them zero or
  negative in double precision and stopped ("tets with zero or
  negative volume"). Such a tet is now tried again in double-double and
  passes when it is positive there; an interior flat tet whose 4
  vertices lie on a circle passes as a Delaunay tie (no volume, faces
  of zero area). On another mesh the Delaunay check reported -0.41 for
  a face that is exactly Delaunay (+0.41): the side of the face normal
  was taken from the vertex across the face, which in a tet flat to
  round-off lies in the face's plane; a tet's face normal now comes
  from LaGriT's face order. Both meshes now give their .stor and
  control volumes; connect / exact was right in both.

### Documentation

- **Tutorial, [From Surfaces to a Conforming Voronoi Mesh](../tutorial/conforming_voronoi/index.md):**
  the whole way with a model of five units, one of which ends inside: the
  surfaces between the units, tets, `condition / thin_units`,
  `extract / surfmesh`, `createpts / conforming_voronoi`, `connect`,
  `cv_check`, the FEHM files. One input file, about 50 seconds, what LaGriT
  prints in each step, and what changing the numbers does.
- **Manual, [COMPUTE](../docs/commands/COMPUTE.md):** a table says where in
  the test suite each keyword's input files and complete runs are, and how
  to run one; links to definitions of the medial axis and of a piecewise
  linear complex (PLC); `linear_extrapolate` is given as the old name of
  `linear_transform`.

### Pull requests

| Date | PR | Description |
| --- | --- | --- |
| 2026-12-30 | | createpts / conforming_voronoi / cells_across, n / t_min, distance: the size of the cells follows the thickness of the materials, about n cells across each one, thin or thick |
| 2026-12-30 | | compute / plc_check: a table of the thickness of each material |
| 2026-12-30 | | dump / fehm, stor, pflotran: `paraview`, root also writes the control volumes for ParaView, from one computation; `paraview_mesh, off` (also dump / control_volume, cv_dual) leaves out the file with the tets |
| 2026-12-30 | | createpts / conforming_voronoi: a long run shows how far it is; the fill of the inside is faster, the vertices are the same |
| 2026-12-30 | | stack: material numbers always set itetclr, surfaces that do not fit are refused, memory errors fixed; read / lagrit reads all mesh objects of any lagrit file, ascii lagrit files have 17 digits; new suites test_stack, test_lagrit_file |
| 2026-12-29 | | Documentation: the pictures of the demo page work again; new demos for add, append, delete, intersect, match and merge of addmesh, with input files that need no other files |
| 2026-12-29 | | addmesh / delete: no overlapping cells left; the search for the cell of a point no longer writes past the end of a list; suite test_addmesh, deck am13 |
| 2026-12-29 | | docs: EXTRACT/SURFMESH, a new drawing: the normal points from itetclr1 to itetclr0 (the old one had it the other way) |
| 2026-12-29 | | docs: in the example input files, names of mesh objects begin with mo_, not cmo_ (cmo is the current mesh object) |
| 2026-12-29 | | dump / stl follows the rules of the format; ERRORs for what STL can not hold, WARNINGs for surfaces that are not closed; dump / file.stl; new suite test_stl |
| 2026-12-02 | | test_connect_timing (BIG=1): 3D connect / exact, with and without desliver, on random points and on a jittered lattice; the cost of exact and desliver, the slivers flipped and left |
| 2026-12-02 | | connect / exact / desliver [, tol] (default 1e-10; desliver, 0 off): near-tie slivers removed by 3-2 and 4-4 flips, Delaunay within tol; suite test_connect_desliver; test_connect_exact with and without |
| 2026-12-29 | | docs: new figures for all demos in place of the GMV pictures; their input files run again and need no files that are not there; Contact goes to the GitHub site |
| 2026-12-27 | | GitHub checks: macOS runs after a merge and by hand, not on pull requests (GitHub is short of Macs) |
| 2026-12-01 | | define: an integer value also read where a real is expected (was 0: a user's box limits), a whole real where an integer is; test_input_lines il14 |
| 2026-11-24 | #352 | dump / control_volume / paraview, 2D: a polygon's material is its vertex's imt1; new cell field itetclr |
| 2026-11-25 | | docs: createpts_poisson.md, a control-file line can be up to 1024 characters (it said 80) |
| 2026-11-24 | #351 | dump / control_volume: exclude, the ghost generators' materials left out of the files |
| 2026-11-26 | | cmo / delatt and DELATT -all- (GitHub #163, #108); cmo / status of a deleted mesh object (#159); math with imt (#31); setatt with a word for a number (#55); suite test_cmo_commands |
| 2026-11-24 | | docs: Outside zones, how top, bottom, left_w, right_e, front_s, back_n are chosen (OUTSIDE_ZONES.md, linked from DUMP3) |
| 2026-11-26 | | perturb, extract / isosurface, shtgtsfp: their memory partition named (an unset name; a crash on a GitHub runner in level01/createpts_filter) |
| 2026-11-23 | #350 | cmo / addatt / edge_lengths_*: an ERROR, not a crash, on a mesh object with no nodes or cells |
| 2026-11-26 | | connect with an intrface surface: no crash when the mesh object has no constraint table (icontab); the createpts / amr demo runs (test_createpts cp53); icontab described in meshobject.md |
| 2026-11-26 | | extract / surfmesh: z kept for a 2D mesh in the x-z or y-z plane (GitHub #4); suite test_extract_surfmesh |
| 2026-11-25 | | parser: a whole number written as a real (3. 1e1) is also read as an integer, not as 0 |
| 2026-11-30 | | infile of a missing file: an ERROR (it made an empty file); createpts / poisson_disk: an ERROR for a missing control file (memory was corrupted); test_input_lines il13, test_poisson_command_errors err36 |
| 2026-11-26 | | intradd (recon after an interface): the cell arrays looked up again after the mesh object grows (freed memory read and written; valgrind, level01/recon1) |
| 2026-11-25 | #363 | createpts / poisson_disk / 3d_box: the edge buffer's face lattice made face by face, memory as the face area, not the box volume |
| 2026-12-27 | | read / vtu: a .vtu file (dump / vtu, ParaView) into a mesh object; new suite test_read_vtu |
| 2026-11-26 | | read / avs: an ERROR for a cell vertex number past the last vertex (GitHub #176) and for a missing file (GitHub #112) |
| 2026-11-29 | | reads past an array's end (or of element 0) in tests that join a bound check with .and. / .or.: 15 files |
| 2026-11-26 | | intersect: interface vertices of the new line mesh object found from its own cell colors (it read past the first input's color array; valgrind, level01/intersect) |
| 2026-11-24 | | GitHub checks: a change of documentation only (docs/, .md files) no longer builds and runs the suites |
| 2026-12-27 | | GitHub checks: a pull request runs the suites its changes can affect, or those its description names (Suites: ...); master runs all |
| 2026-11-29 | | GitHub checks: the Linux jobs drop the runner's packages.microsoft.com apt source before apt-get update (it failed a job with 403 on Nov 26) |
| 2026-11-26 | | icharlnf, icharln: no read past the end of a word that fills its length (valgrind) |
| 2026-11-24 | | exclude: refused when the excluded materials do not surround the model (exclude_force); pieces of the faces shared with them, each closed |
| 2026-12-29 | #420 | createpts / conforming_voronoi, a new command: vertices whose Voronoi cells follow the surfaces of a model, 3D and 2D; suite test_conforming_voronoi |
| 2026-12-30 | | dump / fehm, dump / control_volume, compute / cv_check: the report ends with a block COMPUTATIONAL MESH, THIS IS WHAT MATTERS, with a verdict for each check; with `exclude` the numbers of the whole mesh have a header that says so. A WARNING if `exclude` matches no vertex |
| 2026-12-30 | | screen and log files: a line ends at its last character, no more blanks up to column 80 |
| 2026-12-30 | | createpts / conforming_voronoi: the largest size is `h_ceiling` (as in hfield / create), no longer `h`: a deck with `define / h / 400.` broke every later `h, ...` |
| 2026-12-30 | | connect: memory for the materials of the vertices no longer grows with the largest imt. A million vertices with ghosts of imt 999 took 9 GB for it |
| 2026-12-30 | | condition / thin_units: the wall of a cut was folded where several units end close together. Suite case co23 |
| 2026-12-29 | | condition / thin_units: thin sheets were left, or the wall of a cut was folded, where a cut goes on through a thin unit whose mesh has vertices in the middle of its walls (hextotet / 24); compute / plc_check reported them. Suite cases co21, co22 |
| 2026-12-29 | | dump / fehm, file _multi_mat.zone: time and memory grow with the size of the mesh, not with its square; the second numbers are sorted too; room for more than 9,999,999 vertices |
| 2026-12-29 | #420 | condition / thin_units: models in 2D (triangles); pinch-outs above or below a thick unit that has one flat and one sloping side were missed; suite cases co18 to co20 |
| 2026-12-28 | #414 | condition / thin_units, a new command: nothing in a tet mesh thinner than t_min; suite test_condition |
| 2026-12-28 | | docs: COMPUTE, links to every command and back to the top, a heading and a line between them |
| 2026-12-28 | #413 | compute / plc_check / t_min, thin: places thinner, closer or shorter than a distance; suite cases pc13, pc14 |
| 2026-12-26 | | compute / plc_check: closed, materials, geometry; patches, feature lines, corners; suite test_plc_check |
| 2026-12-26 | #401 | compute / cv_check: the control volumes against the input surface, conformity and volumes; bad_faces; suite test_cv_check |
| 2026-11-23 | #349 | compute / medial_axis: the medial axis and thickness of a surface; suite test_medial_axis |
| 2026-11-25 | | dump / coord and dump / fehm: the elem list of a quad mesh (GitHub #289); a WARNING when no elem list is written |
| 2026-12-27 | | dump / vtu: a mesh object as a VTK XML file for ParaView, binary or ascii; new suite test_dump_vtu |
| 2026-11-25 | #364 | createpts / poisson_disk / 3d_box: face_lattice adaptive, the box faces follow h (the default with h_lookup octree and a control file); face_lattice uniform for the old lattice |
| 2026-11-26 | | parser: every token value cleared before each command; cmo / addatt reads its default only when given (after #370 a default could be the previous command's 1.) |
| 2026-11-25 | #365 | createpts / poisson_disk / 3d_box: face_lattice_factor (default 1.5): face edges about as long as the tet edges inside, the gap to the face vertices grown with it |
| 2026-11-25 | | file names up to 132 characters in read, dump, infile and the set writers; WARNING after the command for tokens used cut; suite test_long_names |
| 2026-11-29 | | createpts / poisson_disk: control file and octree_dump names up to 132 characters; test_long_names ln07 |
| 2026-11-24 | | docs: DUMP3, the link to Outside zones was shown as code (an indented paragraph after a code block); now a paragraph with a live link |
| 2026-11-24 | #353 | dump / fehm and dump / stor: exclude, the ghost generators left out of every file; outside zones from the faces shared with the ghosts |
| 2026-12-02 | | dump / control_volume / paraview with exclude: the ParaView files leave out the excluded vertices (the ghosts), as the .stor does: ROOT_cells.vtu has the model's cells only |
| 2026-12-02 | | docs: connect_notes, a figure of how a near-tie sliver forms between two diagonals and how desliver's 3-2 flip removes it |
| 2026-11-26 | | unset values found by valgrind: connect's material list size, poisson_disk 2D grid lookups and names, dump / avs character attributes, crush_thin_tets, cmo / addatt value token, stack / fill trunc, recon fnd2to3i, connect's failed-vertex list, cv_dual option lines, cmo_get_stdptrs, extract / surfmesh mode |
| 2026-11-26 | | connect and its interface pass with imt above 32 (the material list sized from the largest imt); dump / avs leaves character attributes out of the header; suites test_connect_options od01, od02, test_avs_io ak16 |
| 2026-11-26 | | input without finish: finish assumed (GitHub #22); 2D connect's enclosing triangle printed with blanks (#67); refine_tet_add.f epsilonl a real (#242) |
| 2026-11-24 | | dump / control_volume / paraview, 3D: no crash at a vertex with many tets (buffers sized from the mesh); suite case sphere_shell |
| 2026-11-24 | | dump / control_volume / paraview: a cell's face points in one flat buffer (memory linear in the most tets at a vertex); suite case cylinder_axis |
| 2026-11-24 | | cv_dual: the circumcenter of a nearly flat tet in double-double (connect / exact with points on common spheres); suite case mirror_seeds |
| 2026-12-01 | | cv_dual: tets flat to round-off pass the mesh check (sign in double-double), an interior flat tet on a circle passes as a tie, and a tet face normal comes from the face order (Delaunay check); suite cases round_off, flat_tie, sliver_pair |
| 2026-12-27 | | docs: REFINE Examples, six complete input files; REFINE, how to keep a refined mesh Delaunay; suite test_refine_examples |
| 2026-12-26 | | refine: 18 bugs (wrong or overlapping cells, psets with edge and face, itp1, crashes on triangles), aspect / lambda / cel on triangles, a "did nothing" message; suite test_refine |
| 2026-12-28 | | hextotet / 5: 1,000,000 hexes in 6 s (before, not done after 9 minutes); tets match in separate pieces and for any vertex numbering |
| 2026-12-28 | | math: mixed integers and reals, floor and ceiling, one-value attributes, integrate; addatt minnode and maxnode; interpolate: an ERROR for an unknown option; new suite test_attributes |
| 2026-12-29 | | addmesh: add refines, match keeps the shape, append never uses a material number twice, excavate connect, reflect and 11 more fixes; new suite test_addmesh |
| 2026-12-29 | | pset, eltset, rmpoint: a name used again starts empty, not no longer changes other sets, 64 eltsets, 12 more fixes; new suite test_sets |
| 2026-12-29 | | rotatept: a true rotation; rotateln, trans original and center, scale absolute (degrees), coordsys with brick and quadxy, rm on faces: fixed; new suite test_transform |
| 2026-12-29 | | manual: format of tables, broken links and pictures, stray markup; no code |
| 2026-12-28 | | extract: normals of plane and isosurf turned (along the plane normal, up the field); no holes on any cell type; intrface on all cell types; 1,000,000 vertices in 2 s; new suite test_extract |
| 2026-12-26 | | refine / edge on triangles: a triangle cut more than once, the pieces found by their vertices, not by position; test_refine uneven_tri_edge |
| 2026-12-27 | | docs: COMPUTE, where the examples are in the test suite, links to definitions of the medial axis and the PLC |
| 2026-12-29 | | cmo / addatt / circumradius: the radius of the circle or sphere through the vertices of each triangle or tet; new suite test_circumradius |
| 2026-12-30 | | cmo / addatt keywords: an existing attribute of the wrong kind is refused; voronoi_varea does not add up; synth_normal_area, synth_normal_angle and avgnodes, sumnodes, minnodes, maxnodes fill their attributes; test_attributes at11 to at13 |
| 2026-12-30 | | addmesh / excavate: a 2D mesh1 is accepted again (dfnWorks meshes every fracture with it; refused since #423); test_addmesh am14 |
| 2026-12-30 | | connect: at most 20 progress lines, 3 s or more apart (3,000,000 vertices: 8 lines, 600 before); an ERROR in a mesh object for hexes, prisms, pyramids, quads or hybrid cells, where it wrote a wrong mesh or crashed; test_connect_options oe01 to og01 |
| 2026-12-30 | | an ERROR in place of a crash: 29 commands (surface, pset, eltset, setpts, filter, rmpoint, trans, connect, ...) with no current mesh object, 6 of them with one that has no vertices; extract from a mesh object without cells; quadxy, quadxyz with a count of 0; test_cmo_commands cc05 to cc08 |
| 2026-12-30 | | dump / avs, dump / att_node, att_elem, cmo / printatt: numbers below 1e-99 or from 1e100 on keep their E (1.25E-150, not 1.25-150); test_avs_io av20, test_cmo_commands cc09 |
| 2026-12-30 | | compute / plc_check / t_min: no "no problem found" after "NOT fit to mesh"; README: conforming Voronoi meshes are part of LaGriT |
| 2026-12-31 | | connect in 2D: an edge between triangles of different materials is flipped too where that makes the mesh Delaunay, unless both its vertices are interface points. In a 2D conforming Voronoi mesh one to three edges outside the model could stay, and dump / fehm refused the mesh; test_connect_2d cd14 |
| 2026-12-31 | | compute / cv_check, dump / fehm, stor, pflotran, control_volume: a short report, every number if a check is not OK, and what to try; `mode / verbose / on` prints every line; new suite test_short_reports |
| 2026-12-31 | | screen output: no prompt and none of LaGriT's own commands for an input file; short reports of stack, hextotet, condition, extract, plc_check, createpts / conforming_voronoi, connect; a summary at the end; vertices in no cell are a check |
| 2026-12-31 | | createpts / conforming_voronoi: no stop on rough or steep closed surfaces; suite test_cvor_rough |
| 2026-12-31 | | compute / plc_labels, a new command: itetclr0 and itetclr1 of a closed surface without materials; suite test_plc_labels |
| 2026-12-31 | | compute / plc_check without itetclr0 and itetclr1: an edge where three triangles meet is no longer an open edge; it says that plc_labels sets them. Suite case pc09 |
| 2026-12-31 | | connect in 2D: no vertices left out where triangles are very small; no stop where one vertex replaces more than 1152 triangles; suite cases cd15 to cd19, cv26 |
| 2026-12-31 | | docs: tutorial From Surfaces to a Conforming Voronoi Mesh |
| 2026-12-31 | | createpts / conforming_voronoi: where it stops it says why, with the numbers of the two triangles: they touch or cross, or the place is too narrow; once it always said touch or cross |
| 2026-12-31 | | compute / plc_check: the smallest angle between two triangles and where it is; a NOTE under 10 degrees: a sharp wedge, or a fold |
| 2026-12-31 | | compute / plc_check finds triangles that cross or touch each other (exactly; new file src/lg_tri_cross.c); before, such a surface was called GOOD |
| 2027-01-01 | | createpts / conforming_voronoi: the search for holes between the balls was very slow where large balls are near very small ones: more than 30 minutes on two scanned models, now 7% of the time; suite case cr08 |
| 2027-01-01 | | compute / plc_check / h_ceiling, ball_size: how small the cells have to be, and where, before there is a mesh; suite case pc18 |
| 2027-01-01 | | createpts / conforming_voronoi / h_floor: a smallest size for the cells at the surfaces; compute / plc_check / h_floor; new file src/plc_cross_lg.f90; suite cases cr09, pc18 |
