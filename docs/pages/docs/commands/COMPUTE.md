---
title: COMPUTE 
tags: compute, signed_distance_field, distance_field, medial_axis, cv_check, plc_check, plc_labels
---

<a name="top" style="scroll-margin-top: 90px;"></a>

# COMPUTE

----------------------


This command contains modules that compute various attributes and functions based on one or more mesh objects. This operation will (often) result in new attributes
being added to the mesh objects. The action of the command will be controlled by the keyword in the second argument position.  


Jump to a command:

| keyword | what it computes | |
|---|---|---|
| [`distance_field`](#distance_field) | the distance from every vertex to a mesh object | [example](#distance_field_example) |
| [`signed_distance_field`](#signed_distance_field) | the same to a surface, positive above it and negative below | |
| [`linear_transform`](#linear_transform) | an attribute of a surface carried into a 3D mesh | |
| [`medial_axis`](#medial_axis) | the medial axis of a surface, and the thickness | [example](#medial_axis_example) |
| [`cv_check`](#cv_check) | how well control volumes follow the surface they were made for | [example](#cv_check_example) |
| [`plc_check`](#plc_check) | whether a surface is fit to mesh from; its patches, lines and corners | [example](#plc_check_example) |
| [`plc_labels`](#plc_labels) | which material is on each side of every triangle of a surface that has no labels | [example](#plc_labels_example) |

## SYNTAX

<pre>
<b><a href="#distance_field">compute/distance_field</a></b>/mo_sink/mo_source/distance_field_attribute/[vertex|facet]
 
<b><a href="#signed_distance_field">compute/signed_distance_field</a></b>/mo_sink/mo_source/distance_field_attribute
  
<b><a href="#linear_transform">compute/linear_transform</a></b>/mo_main/mo_surface/[direction/att_name]

<b><a href="#medial_axis">compute/medial_axis</a></b>/mo_axis/mo_surface/[in|out|both]/[alpha_sharp]/[rmax]

<b><a href="#cv_check">compute/cv_check</a></b>/mo_mesh/mo_plc/[<b>exclude</b>, imt_id_ghost [imt_id_ghost ...]]/
                 [<b>bad_faces</b>, mo_bad [, threshold]]

<b><a href="#plc_check">compute/plc_check</a></b>/mo_plc/[<b>lines</b>, mo_lines]/[<b>corners</b>, mo_corners]/
                  [<b>patch</b>, patch_name]/[<b>sharp_angle</b>, angle]/[<b>t_min</b>, distance]/[<b>thin</b>, mo_thin]/
                  [<b>h_ceiling</b>, size]/[<b>h_floor</b>, size]/[<b>ball_size</b>, size_name]

<b><a href="#plc_labels">compute/plc_labels</a></b>/mo_plc
</pre>


 
<a name="distance_field" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / distance_field

**`distance_field`** is the keyword for distance field calculation. Determine
  the minimum distance from mo_source (its vertices, or with `facet`
  its cells) to every vertex in mo_sink and place the result in the
  vertex based floating point attribute,
  distance_field_attribute in mo_sink. The computation is
  accelerated by using the [kdtree](kdtree.md) search algorithm.

  - **`vertex`** (the default, the same as no sixth word): the distance
  from each vertex of mo_sink to the nearest **vertex** of mo_source.
  - **`facet`**: the exact distance from each vertex of mo_sink to the
  nearest **point** of the cells of mo_source, which may be inside a
  cell, on an edge or at a vertex. mo_source holds triangles and line
  segments (in any mix), or quads only; each quad is cut into 4
  triangles at its center (as by `hextotet / 4`) for the distance.
  Other cell types (tets, hexes, ...), quads mixed with other cells and
  a mo_source with no cells are refused with an ERROR, and no
  attribute is made. The candidate cells come from a k-D tree of the
  cells' bounding boxes (a sphere of 5,120 triangles and 68,921 sink
  vertices: well under a second).

  With `vertex`, a point on a triangulated surface, in the middle of a
  triangle, is given a distance up to about the triangle's
  circumradius (about 0.58 times the edge length for an equilateral
  triangle) instead of 0. The difference shrinks with the distance from
  the surface (about r^2 / 2d far away). Use `facet` when the distance
  near the surface matters, for example for an h field graded from a
  surface.


[Example](#distance_field_example) &nbsp;|&nbsp; [Return to the top](#top)

<a name="signed_distance_field" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / signed_distance_field

**`signed_distance_field`** is the keyword for signed distance field
  calculation. Determine the minimum distance
  from any vertex in mo_source to every vertex in mo_sink and place the
  result in the vertex based floating
  point attribute, distance_field_attribute in mo_sink. The
  computation is accelerated by using the
  [kdtree](kdtree.md) search algorithm.

This option requires the `mo_source` MUST be either a triangle or quad surface mesh object. If the surfaces form a topologically closed volume then
positive, 'above' distance is in the     direction of the surface normal vector. Negative is 'below' the
surface. If the surface is not a closed     volume, then the assumptions described in the
  [surface](SURFACE.md) command are used to determine what is above and what is below the surface.
 

[Return to the top](#top)

<a name="linear_transform" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / linear_transform

**`linear_transform`** is the keyword for an extrapolation from an attribute
  value in a surface onto every vertex of a 3D mesh. (Its old name,
  `linear_extrapolate`, still works.)
  
Given a 3D mesh and a 2D surface, this command will extrapolate a scalar value from that surface
  onto every point of the mesh. This can be used to (for
  example):
 
  -   Propagate head values from a surface onto all vertices of a
      mesh.
  -   Expand a mesh to fit a surface, by propagating the
      appropriate spatial coordinate.
  -   Compute the depth relative to a topographic surface to each
      vertex of a mesh.

 
This is highly dependent on the spatial relation between the mesh
and the surface - values from the surface are extrapolated "downward" into the mesh in the direction
  specified in the command. The
  direction specified in the command must be one of
   `zpos, zneg, ypos, yneg, xpos, xneg`
   
  For example,
  specifying [zpos] will result in the upper (positive
  z-axis) side of the mesh having attribute values conforming exactly
  to those on the surface, while the
  lower side of the mesh will have whatever attribute values it had
  previous, with all vertices in between
  having attribute values distributed linearly between the two
  extremes. If a direction is not specified,
  it will default to zpos. If an
  attribute is not specified, it will default to the spatial attribute
  appropriate
  to the chosen direction (i.e. if the direction is
  yneg, the attribute will default to yic, the
  y-coordinate of
  each vertex. The attribute chosen must already exist in both the
  surface and main meshes.
 
[Return to the top](#top)

<a name="medial_axis" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / medial_axis

**`medial_axis`** is the keyword for the
  [medial axis](https://en.wikipedia.org/wiki/Medial_axis) of a surface and
  its thickness. At every vertex P of `mo_surface` (a line mesh in a
  plane, 2D, or a triangle surface, 3D) it grows the largest ball that
  is tangent to the surface at P and holds no part of the surface (a
  shrinking ball). The ball's center is a point of the medial axis (the
  medial lines in 2D, the medial surface in 3D) and twice its radius is
  the thickness of the material at P.

- `mo_axis`: the new mesh object of medial points, one per vertex of
  `mo_surface` and side, with no cells (replaced if it exists). Its
  vertex attributes: `ma_r` the radius; `ma_src` the surface vertex;
  `ma_side` 1 in, 2 out (and `imt` the same); `ma_angle` the object
  angle in degrees, the widest angle at the center between P and a
  point where the ball touches the surface (a ball can touch along a
  ring, as in an ellipsoid); `ma_keep` 1 kept, 0 flagged.
- `mo_surface`: lines only or triangles only (convert quads with
  `grid2grid / quadtotri2` or `quadtotri4`). It gets `ma_thick_in`
  (2 x the radius) and `ma_keep_in`, and with `out` or `both` also
  `ma_thick_out` and `ma_keep_out`. The thickness can be used as a
  resolution field, for example in `poisson_disk`.
- `in` (the default), `out` or `both`: the side the balls grow into.
  `in` is against the normals: in 3D the cells' normals (a closed
  surface with outward normals: the inside); in 2D the normal of a
  segment is its direction crossed with the plane's axis (+z for a mesh
  in the xy plane), so a loop traversed counterclockwise has its inside
  on the `in` side. `both` grows two balls at every vertex, one into
  each side; use it for an interface between two materials.
- `alpha_sharp`: degrees, default 35. A corner wider than this
  (measured inside the material) has a branch of the medial axis that
  says nothing about thickness; its balls have an object angle under
  180 - `alpha_sharp` and are flagged (`ma_keep` 0). A wedge of angle a
  gives the angle 180 - a, so a pinch-out sharper than `alpha_sharp` is
  measured and kept. 0: nothing is flagged by its angle.
- `rmax`: the largest radius, default the diagonal of the surface's
  bounding box. A ball not stopped at `rmax` (the open side of a
  surface) keeps the radius `rmax` and is flagged.

Also flagged, with radius 0: a vertex with no normal; in 2D a vertex
that is not on exactly two segments (a junction or an end); in 3D a
vertex on an edge of three or more triangles (where three or more
materials meet).
The flagged points stay in `mo_axis`, so `pset` and `rmpoint` can
remove them (see the example). Vertex normals are the angle-weighted
average of the triangles' normals at P (3D) and the average of the two
segments' normals (2D).

The search uses the [kdtree](kdtree.md) of the surface's cells and the
exact nearest point on a triangle or segment, as `distance_field` /
`facet` does. A faceted surface always cuts a tangent ball a little
near P (the sag of its facets): points seen from the center within 90
degrees of P count only when they are closer than r (1 - cos 10°), so
turns of up to 20 degrees per vertex are read as a sampled smooth
surface and sharper ones as corners; points further round count
exactly. Flat faces give exact thicknesses; on curved surfaces the
error falls as the square of the edge length (a circle of 128
segments: 1e-4 of its radius). A surface coarser than 20 degrees per
vertex (a circle of 16 segments) is a polygon with corners, and its
balls are flagged. The balls flagged near rounded ends (an ellipse's)
can be a few percent too large; the kept ones are accurate. About 0.5 s
for a surface of 41,600 triangles.

**Resolution of the output.** `medial_axis` has no resolution
parameter: `mo_axis` gets one point per vertex of `mo_surface` and side,
so its resolution is the resolution of the input surface. The medial
points are as dense as the surface's vertices, and they follow them: a
slab gives two interleaved rows on its mid-plane, one from each face,
and a whole circle or sphere gives a single center. The thickness
attributes are likewise one value per surface vertex.

It is up to the user to give the input surface a resolution compatible
with the output resolution wanted. LaGriT has tools to make a surface
finer or coarser before `compute / medial_axis`:

- [refine2d](refine2d.md) splits every triangle into 4 by bisecting its
  edges, doubling the resolution of a triangle surface each time it is
  called. It works on triangles only: convert a quad surface to
  triangles first with [grid2grid](GRID2GRID.md) (`quadtotri2`, or
  `quadtotri4` with a new point at each quad's center).
  `compute / medial_axis` itself also needs triangles (or lines), so a
  quad surface is converted with `grid2grid` in any case.
- [refine](REFINE.md) with `maxsize` or `rivara` refines to a size the
  user gives (for example edges longer than a length), for a
  triangulation whose resolution varies.
- [derefine](DEREFINE.md) removes points to make a mesh coarser.

The new vertices of a refinement lie on the old triangles, so refining
gives more medial points and thickness values but no more geometric
detail than the surface had: a sphere of 1280 triangles refined once
with `refine2d` (642 to 2562 vertices) gives four times as many balls,
with the accuracy of the 1280 triangles.

`compute / distance_field` gives the distance from points to a surface
everywhere on a background mesh; the medial axis is where that field
has a ridge. `medial_axis` finds those points directly from the
surface and gives the thickness at every surface vertex.

[Example](#medial_axis_example) &nbsp;|&nbsp; [Return to the top](#top)

<a name="cv_check" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / cv_check

**`cv_check`** is the keyword for checking the control volumes of a tet
  mesh against the surface they were made for. A mesh for a finite
  volume code can honor its input surface with the faces of its Voronoi
  control volumes (a
  [conforming Voronoi mesh](createpts/createpts_conforming_voronoi.md)); `cv_check` measures how
  well it does.

- `mo_mesh`: the mesh, tets that are Delaunay, with the vertices'
  materials in imt. It is not changed.
- `mo_plc`: the input surface, triangles that share their vertices
  (convert quads with `grid2grid / quadtotri2`). It is not changed. For
  the volumes it needs the cell attributes `itetclr0` (the material on
  the side the normal points to) and `itetclr1` (the other side), 0 for
  outside, as `extract / surfmesh` makes them. Without them everything
  else is still reported; all its triangles must then be turned the
  same way. `compute / plc_check` (below) says whether a surface is fit.
- `exclude`, imt_id_ghost: the materials of the ghost vertices around
  the model, if it has any, as in
  [dump / control_volume](dump/DUMP_CONTROL_VOLUME.md): `exclude, 4`.
  Their faces with the model are checked, their volumes are not.
- `bad_faces`, mo_bad, threshold: a new mesh object (replaced if it
  exists) with one point at the center of each bad face: a face whose
  distance from the surface is more than `threshold` times the local
  feature size (default 0.05). See its attributes below.

![A tilted face between two control volumes, its distance from the input surface, and the local feature size as the radius of the largest ball in the layer](figures/cv_check_measure.svg)

**What is measured.** The faces are those of the control volumes
between two vertices of different materials, or between a material and
an excluded ghost. The distance of a face is that of its farthest
corner from the nearest point of `mo_plc`. It is divided by

- the size of the cell: the cube root of the larger of the two control
  volumes (a ghost's does not count);
- the **local feature size** of the surface, at the surface vertex
  nearest the face's center. It depends on the surface only, not on the
  mesh. It is the smaller of
    - half the thickness there: the smaller ball of
      `compute / medial_axis / ... / both / 60.`, flagged balls (corners
      wider than 60 degrees) left out;
    - the distance to the nearest part of the surface that has nothing
      to do with that vertex. The surface is cut into smooth patches
      along its feature lines: turns of more than 30 degrees, changes
      of material, and edges that are not on exactly two triangles. A
      vertex's own patches do not count, nor patches that touch them at
      a vertex, nor feature lines that touch them; at a vertex on a
      feature line, any other line counts unless it meets the vertex's.
      Nothing is looked for beyond 20 mean edge lengths.

  Vertices with neither take their neighbors' value, growing along the
  surface. No direction, layer or box is assumed. A surface with no
  other part nearby has no feature size there, and the ratio is 0.

**The report** has one line for each check:

| line | OK | NOTE | LOOK |
|---|---|---|---|
| Delaunay violations, negative volumes, negative coefficients | 0 | | more than 0: wrong for a flow code |
| worst face off its surface, over the size of its cell | up to 10% | above 10%, for at most 1% of the faces | above 10%, for more of the faces |
| largest error of a volume, against the surface | up to 1% | up to 5% | above 5% |

A NOTE does not make the mesh wrong. For NOTE and LOOK the report says how many faces are off, where the worst is, and what to try: smaller cells, or no thin parts, whichever the numbers point to. The faces with zero area are not in these lines. If a check says LOOK, all the numbers follow; [`mode / verbose / on`](MODE.md) shows them always.

**All the numbers** are, for each of the two ratios, how many faces are
beyond 5% and beyond 10%, and the worst; where the worst is; the same
for every pair of materials; and each material's volume, from the
control volumes and from the surface. Many faces can have **zero area**
(all the tets around their edge have the same circumcenter, as in a
grid or in mirrored seeds). They hardly change how many faces are beyond, but
there can be several times as many of them as of the others, which
makes the percentages smaller; so everything is given without them and
with them. A material whose triangles do not close has no volume to
compare. The distance is one-sided: it says how far the faces are from
the surface, and not whether every part of the surface has a face near
it. A ridge that the mesh cuts off shows in the volumes.

**`mo_bad`** has the vertex attributes

| attribute | what it holds |
|---|---|
| `rel_feature` | the distance over the local feature size |
| `rel_cell` | the distance over the size of the cell |
| `dist` | the distance |
| `zero_area` | 1: the face has zero area, 0: it has not |
| `vertex_i`, `vertex_j` | the two vertices of `mo_mesh` on either side of the face |

`dump / avs / bad.inp / mo_bad` writes it for ParaView (no file if no
face is bad and `mo_bad` is empty). The current mesh object stays
current.

**Good to know.** The check runs the same code as `dump / control_volume`: a mesh
that is not Delaunay is an ERROR, and the places are in violations.vtu. With 9,200 cells and 38,000 surface triangles, a run
that connects the seeds and checks them takes about 3 s.

[Example](#cv_check_example) &nbsp;|&nbsp; [Return to the top](#top)

<a name="plc_check" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / plc_check

**`plc_check`** is the keyword for checking a surface before meshing
  from it, and for finding its smooth patches, feature lines and corners.
  The surface is one of triangles with a material on each side, as
  `cv_check` takes: a PLC, a piecewise linear complex. A PLC is a set of
  vertices, straight edges and flat faces that meet only at shared
  vertices and edges. It is the 3D version of the
  [planar straight-line graph](https://en.wikipedia.org/wiki/Planar_straight-line_graph);
  Wikipedia has no page on the PLC itself, but section 3.1 of
  [Diazzi et al. (2023)](https://arxiv.org/pdf/2309.09805) defines it. The keywords after
  `mo_plc` can come in any order; with none of them `plc_check` only
  prints its report.

- `mo_plc`: triangles that share their vertices (convert quads with
  `grid2grid / quadtotri2`), with the cell attributes `itetclr0` (the
  material on the side the normal points to) and `itetclr1` (the other
  side), 0 for outside, as `extract / surfmesh` or
  [`compute / plc_labels`](#plc_labels) makes them. Without them
  the materials are not checked. `mo_plc` is changed only by `patch` and
  `ball_size`.
- `lines`, mo_lines: the feature lines as a new mesh object of line cells
  (replaced if it exists).
- `corners`, mo_corners: the corners as a new mesh object of points.
- `patch`, patch_name: the number of each triangle's patch, as a cell
  attribute of `mo_plc`. It is made if it is not there. A whole-number
  cell attribute that is there is written over, for example `itetclr`.
- `sharp_angle`, angle: degrees, default 30. The surface has a feature
  line where it turns by more than this.
- `t_min`, distance: also asks whether anything in the surface is thinner,
  closer or shorter than this distance (below). Use the smallest thickness
  that you want to mesh.
- `thin`, mo_thin: with `t_min`, the points where something is too close or
  too short, as a new mesh object of points (replaced if it exists).
- `h_ceiling`, size: how small do the cells have to be, and where? Give the
  `h_ceiling` that you want to use in
  [`createpts / conforming_voronoi`](createpts/createpts_conforming_voronoi.md)
  (below).
- `h_floor`, size: with `h_ceiling`, no ball is smaller than this, as with
  [`h_floor`](createpts/createpts_conforming_voronoi.md#h_floor) in
  `createpts / conforming_voronoi`.
- `ball_size`, size_name: with `h_ceiling`, the radius of the smallest ball on
  each triangle, as a cell attribute of `mo_plc`. It is made if it is not there.
  Color the surface by it to see where the cells will be small.

**What is checked.**

1. *Geometry*: triangles of zero area; the same triangle twice; separate
   vertices at the same place (closer than 1e-6 of the mean edge length:
   the triangles do not share them, so the surface is open there);
   vertices on no triangle.
2. *Closed*: around every material, an even number of its triangles meets
   at every edge. An edge where this fails is an open edge. Without
   materials, an edge on one triangle only is.
3. *Materials*: going around an edge from one triangle to the next, both
   must have the same material between them. This finds triangles whose
   two materials are swapped, which leave everything closed. A material
   with a negative volume is inside out. Without materials: two triangles
   that share an edge must be turned the same way.
4. *Triangles that cross or touch*: two triangles may have only whole vertices
   or one whole edge in common. Any other point that they have in common is a
   mistake, also where one only touches the other: a vertex on the inside of a
   triangle, or two bodies side by side whose triangles do not match. This is
   decided exactly, so two surfaces that are very close but do not touch are
   fine here (`t_min` finds them). Places that cross can come from filling the
   holes of a scanned surface, for example. Nothing can be meshed from such a
   surface. A million triangles take about 2 seconds.
5. *The smallest angle* between two triangles at an edge, and where it is.
   Under 10 degrees it gets a NOTE. That is not wrong: units can end in a
   sharp wedge, and such a model can be meshed. But the cells there get very
   small, and on a scanned surface it can be a fold, where the surface
   doubles back on itself: a mistake. The result is then `GOOD, no problem
   found, with 1 note`.

The report has one line for each check, with OK, NOTE or LOOK, then the volume and
thickness of each material, and `RESULT: GOOD` or `NOT fit to mesh`. Only if a
check is not OK all the numbers follow: the first three places of each problem,
and one PROBLEM line for each kind. [`mode / verbose / on`](MODE.md) prints them always.

**How thick is each material?** If no problem was found, a table gives the
thickness of every material: the diameter of the largest ball that fits into
it, measured at the vertices of its surface
([`medial_axis`](#medial_axis), both sides). `least` and `largest` are the
extremes; 5%, half and 95% of the material's surface have the values between
them or less. A vertex at a corner, or where three materials meet, has no
ball. A material with vertices only there says `no ball: too few vertices`.
The table helps to choose the size of the cells: with a size of a quarter of
the thickness about 4 cells fit across. `createpts / conforming_voronoi` does
that by itself with
[`cells_across`](createpts/createpts_conforming_voronoi.md#cells_across).

<a name="ball_size" style="scroll-margin-top: 90px;"></a>

**How small do the cells have to be, and where? (`h_ceiling`)** A conforming
Voronoi mesh starts with balls on the surface, and a ball may not reach another
part of the surface. So the cells are small where two parts are near each other:
in thin units, sharp wedges, and folds. One small fold can take most of the cells of a
mesh, and nobody sees it in a picture of the surface. With `h_ceiling`,
`plc_check` puts the balls on the surface as `createpts / conforming_voronoi`
does, without making a mesh, and says what it found:

- how many balls there are. The mesh has about 4 cells for each of them, and
  more where there is a fold;
- the largest radius, the one that half of the balls are under, and the
  smallest;
- up to three places where more than 10% of the balls are close together,
  within 2% of the model's size. Each gets its share of the balls, where it is,
  and the two triangles that are near each other there. The line gets a NOTE. That
  is not wrong: a well in a large model is such a place, too. If it is a mistake
  in the surface, mend it there;
- a remark if there is no such place, but half of the balls are under a tenth of
  `h_ceiling`: then thin parts, bends and edges all over the surface decide the size
  of the cells;
- in both cases also how many balls there would be with an `h_floor` of about 1/100,
  1/30 and 1/10 of `h_ceiling`;
- LOOK, and `NOT fit to mesh: createpts would stop`, where
  `createpts / conforming_voronoi` would stop, and why.

If none of this is there the line says OK, and the surface needs nothing much smaller
than `h_ceiling`. The surface needs materials, and no PROBLEM. `sharp_angle` counts here,
too; without it the balls use 25 degrees, the default of `createpts`. It takes
about as long as the first step of `createpts`: a second for 20,000 balls, and 17
seconds for 57,000 with 70% of them in one fold.

**What is found.**

- A *feature edge* is an edge where the surface turns by more than
  `sharp_angle`, or where the pair of materials changes, or that is not
  on exactly two triangles.
- A *patch* is a piece of the surface between feature edges: triangles
  joined across all the other edges.
- A *corner* is a vertex where one, or three or more feature edges meet;
  or where two meet that lie between different patches; or where a
  feature line bends by more than 30 degrees.
- A *feature line* runs from corner to corner, or closes on itself (the
  rim of a cylinder).

`cv_check` uses the same feature edges and patches (at 30 degrees) for
its local feature size.

| mesh object | attribute | what it holds |
|---|---|---|
| `mo_lines` (cells) | `nfacets` | how many triangles meet there: 1 at an open end of the surface, 3 or more where materials meet |
| | `id_line` | the number of the feature line |
| | `min_angle` | the smallest angle between two neighboring triangles there, in degrees; 360 for a single triangle |
| `mo_corners` (points) | `nlines` | how many feature edges meet there |

**Is it thick enough to mesh? (`t_min`)** A thin unit, a sharp wedge or a short
step needs many small cells. With `t_min`, `plc_check` finds these places before
anyone meshes. The rule, for every patch and every feature line:

- Two that do not touch must be at least `t_min` apart. This finds thin units,
  thin walls between two units, and small steps.
- Two that touch come closer than `t_min` near the place where they touch. That
  is allowed if they open there at 15 degrees or more.
- A patch that folds back must be at least `t_min` from itself.
- A feature line must be at least `t_min` long, from corner to corner.

No direction or layering is assumed. The report gives the number of places that
are too close and their share of the surface, and up to eight places, those with
the largest area first: where the gap is smallest, the gap, what is on its two
sides, the area, and the angle if the two touch and open too little. Then the
feature lines that are too short, the shortest first. It ends with `Fit to
mesh.` or `NOT fit to mesh.` Like a PROBLEM, this is not an ERROR: LaGriT goes
on, and the surface is not changed.

The surface is tested at the centers of pieces with sides of at most `t_min` / 2.
So a spot much smaller than that can be missed, and the area of a small place is
right to about 5%. A surface of 727,000 triangles takes 4 s if nothing is too
close, and 10 s if 7% of it is (without the table of the thickness).

`sharp_angle` matters here: two parts of one smooth patch are not compared
unless they face each other.

| mesh object | attribute | what it holds |
|---|---|---|
| `mo_thin` (points) | `gap` | the distance to what is too close; for a line that is too short, its length |
| | `opens_at` | the angle at which the two open, in degrees; -1 if they do not touch near there |
| | `surf_area` | the area of surface the point stands for; 0 on a feature line |
| | `id_place` | the number of the place; 0 for a line that is too short |

| `mo_plc` (cells) | `patch_name` | the number of the triangle's patch |
| | `size_name` | the radius of the smallest ball on the triangle |

With no feature line, `mo_lines` and `mo_corners` are empty, and
`dump / avs` writes no file for them. The current mesh object stays
current. The table of the thickness takes most of the time: about 7 s for
202,000 triangles.

[Example](#plc_check_example) &nbsp;|&nbsp; [Return to the top](#top)

<a name="plc_labels" style="scroll-margin-top: 90px;"></a>

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## compute / plc_labels

**`plc_labels`** is the keyword for giving a surface its materials. A surface
  that was not made with `extract / surfmesh`, for example one from a CAD or
  geology program, often has triangles only. `plc_labels` finds the regions of
  space that the triangles enclose, numbers them, and writes the numbers on
  both sides of every triangle. Then
  [`createpts / conforming_voronoi`](createpts/createpts_conforming_voronoi.md),
  [`plc_check`](#plc_check) and [`cv_check`](#cv_check) can use the surface.
  It needs no tets and no points inside the regions.

- `mo_plc`: triangles that share their vertices (convert quads with
  `grid2grid / quadtotri2`). Any number of triangles can meet at an edge, they
  can be turned either way, and pieces of the surface can lie inside each other
  without touching, like a lens in a layer.

| cell attribute of `mo_plc` | what it holds |
|---|---|
| `itetclr0` | the region on the side the normal points to (right-hand rule over the three vertices) |
| `itetclr1` | the region on the other side |

The two attributes are made if they are not there, and replaced if they are.
Nothing else in `mo_plc` is changed, and the current mesh object stays current.

**The numbers.** 0 is outside. The regions are 1, 2, 3, ..., from the one with
the lowest center up; at the same height by x, then y. The report shows the
volume and the center of each region, so that you can see which one is which.
The numbers mean nothing else. [The example](#plc_labels_example) shows how to
change them.

**A hollow is a region too.** A closed piece of surface inside another one can be
a lens of another material or a cave: the triangles are the same. It gets a
number like the others. Change it to 0 if it is empty.

**How it works.** Every triangle has two sides. Around each edge the triangles
are sorted by their angle, and two sides that face each other there, with no
triangle between them, are in the same region. Going on from edge to edge gives
the regions of each connected piece of the surface. A piece is inside a region
of another one if that region is all around it. No distance or tolerance
decides anything.

![Left: an edge seen from its end, with three triangles; the sides that face each other are joined, and there are three regions. Right: a section through a box with two layers, a lens and a hollow in the lower one, with their numbers](figures/plc_labels_sides.svg)

**What stops it.** These are ERRORs. The message shows the first three places,
and `itetclr0` and `itetclr1` are not changed:

| ERROR | what to do |
|---|---|
| `not closed, open edges: n` | An edge with one triangle on it: a hole, or a surface that ends inside a region. The region goes through there. Close it, or remove the surface that ends |
| `vertices at the same place as another: n` | The triangles beside them do not share their edges. `filter / 1 0 0` and `rmpoint / compress` join the vertices |
| `triangles of zero area: n`, `edges with two triangles on top of each other: n` | [`plc_check`](#plc_check) shows more. Two bodies that touch often have the wall between them twice |

Surfaces that cross each other without common vertices are not found here;
`createpts / conforming_voronoi` stops there. A surface of 1,300,000 triangles
takes about 1 s, and one with 2,000 separate pieces and 2,500,000 triangles 2 s.

[Example](#plc_labels_example) &nbsp;|&nbsp; [Return to the top](#top)

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## Other commands that compute mesh attributes

Other places to look for modules that compute some standard mesh
  attributes include, [**QUALITY**](QUALITY.md), which
  will compute aspect ratio and volume,
  [**cmo/addatt**](cmo/cmo_addatt.md), which will compute normal vectors, dihedral angles, solid
  angles, median points, Voronoi points and more. User functions can be computed with  [**MATH**](MATH.md).
 


[Return to the top](#top)

<hr style="border: 0; border-top: 4px solid #32383e; margin: 40px 0 24px 0;">

## EXAMPLES

**Where to find input files.** The examples below show the commands; most read
mesh files that are not on this page. Complete runs of every keyword are in the
LaGriT test suite on GitHub:

| keyword | directory | the test nearest to the example |
|---|---|---|
| `distance_field` | [test/suite/test_distance_field](https://github.com/lanl/LaGriT/tree/master/test/suite/test_distance_field) | [df02_sphere.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_distance_field/df02_sphere.lgi): a sphere, `vertex` and `facet`; [df04_lines.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_distance_field/df04_lines.lgi): distance to lines |
| `signed_distance_field` | [test/suite/test_interpolate_compute](https://github.com/lanl/LaGriT/tree/master/test/suite/test_interpolate_compute) | [ic12_signed_distance.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_interpolate_compute/ic12_signed_distance.lgi) |
| `linear_transform` | [test/level03/lin_extp](https://github.com/lanl/LaGriT/tree/master/test/level03/lin_extp) | [test_square.mlgi](https://github.com/lanl/LaGriT/blob/master/test/level03/lin_extp/test_square.mlgi) |
| `medial_axis` | [test/suite/test_medial_axis](https://github.com/lanl/LaGriT/tree/master/test/suite/test_medial_axis) | [ma05_sawtooth.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_medial_axis/ma05_sawtooth.lgi): the 2D teeth; [ma07_wedge.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_medial_axis/ma07_wedge.lgi): the 3D pinch-out; [ma10_biglayer.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_medial_axis/ma10_biglayer.lgi): a layer |
| `cv_check` | [test/suite/test_cv_check](https://github.com/lanl/LaGriT/tree/master/test/suite/test_cv_check) | case cc05_fault in [make_cv_check.py](https://github.com/lanl/LaGriT/blob/master/test/suite/test_cv_check/make_cv_check.py) |
| `plc_check` | [test/suite/test_plc_check](https://github.com/lanl/LaGriT/tree/master/test/suite/test_plc_check) | cases pc02_fault, pc05_holes and pc06_materials, and for `t_min` pc13_t_min and pc14_t_min_fault, in [make_plc_check.py](https://github.com/lanl/LaGriT/blob/master/test/suite/test_plc_check/make_plc_check.py) |
| `plc_labels` | [test/suite/test_plc_labels](https://github.com/lanl/LaGriT/tree/master/test/suite/test_plc_labels) | case pl08_mesh in [make_plc_labels.py](https://github.com/lanl/LaGriT/blob/master/test/suite/test_plc_labels/make_plc_labels.py): from a bare surface to the Voronoi cells |

In the suite directories a Python script (its name starts with `make_`) writes
the mesh files, so they are not on GitHub themselves. To run one test by hand,
from its directory in a copy of the LaGriT repository:

```
 mkdir work
 python3 make_medial_inputs.py work
 cp ma05_sawtooth.lgi work
 cd work
 lagrit < ma05_sawtooth.lgi
```

The scripts are `make_distance_inputs.py` for `distance_field`,
`make_medial_inputs.py` for `medial_axis`, `make_inputs.py` for
`signed_distance_field`, and `make_cv_check.py`, `make_plc_check.py` and
`make_plc_labels.py`, which also write the `.lgi` files. The 00README in each directory tells how to run all
its tests at once. The `linear_transform` test needs no script: run `input.lgi`.

[Return to the top](#top)

<a name="distance_field_example" style="scroll-margin-top: 90px;"></a>

<hr>

### Example: distance_field

**The distance to an arc of vertices.** This example is complete:

                                                                        
  
```  
 cmo / create / mo_src                                            
 createpts/rtz/1,91,1/3.,0.,0./3.,270.,0./1,1,1/                   
 cmo / create / mo_snk                                            
 createpts / xyz / 30 30 1 / -5. -5. -5. / 5. 5. 5. / 1 1 1        

 compute / distance_field / mo_snk / mo_src / dfield             

 finish           
```
  
 <img src="https://lanl.github.io/LaGriT/assets/images/distance_field_01.png" width="300">

The vertex and the facet distance to a coarse sphere (80 triangles,
radius 1, read from an AVS file), on a 121 x 121 grid of points in the
plane z = 0:

```
 read / avs / src.inp / mo_src
 read / avs / sink.inp / mo_sink
 compute / distance_field / mo_sink / mo_src / d_vertex
 compute / distance_field / mo_sink / mo_src / d_facet / facet
 dump / avs / out.inp / mo_sink
 finish
```

 <img src="https://lanl.github.io/LaGriT/assets/images/distance_field_facet.png" width="900">

The vertex distance is 0 only at the sphere's vertices (white dots) and
up to 0.35 too large between them; the facet distance is 0 all along
the surface (the triangles cut by the plane). The test suite
[test/suite/test_distance_field](https://github.com/lanl/LaGriT/tree/master/test/suite/test_distance_field) checks `facet` against a brute-force
computation.

See also the tutorial [Tet Mesh Graded by a Surface's Edge Lengths](../../tutorial/dfn_tet_grading/index.md), which uses `distance_field` in a poisson_disk h field.

[Return to the top](#top)

<a name="medial_axis_example" style="scroll-margin-top: 90px;"></a>

<hr>

### Example: medial_axis

The medial axis and the thickness of a layer (a triangle surface
around it, outward normals). The flagged points are removed from the
medial points with `pset` and `rmpoint`; `compute` leaves the mesh
object that was current before it current, so select `mo_ma` first:

```
 read / avs / layer.inp / mo_s
 compute / medial_axis / mo_ma / mo_s / in / 35.
 cmo / printatt / mo_s / ma_thick_in / minmax
 cmo / select / mo_ma
 pset / pflag / attribute / ma_keep / 1 0 0 / eq 0
 rmpoint / pset get pflag / exclusive
 rmpoint / compress
 dump / avs / medial_points.inp / mo_ma
 finish
```

In 2D, teeth 0.5 high under a flat top (a line mesh): the kept medial
points (blue) run along the middle and every 8th ball is drawn; the
branches into the corners (grey) are flagged. Above the middle tips the
thickness is 1.5:

 <img src="https://lanl.github.io/LaGriT/assets/images/compute_medial_axis_2d.png" width="520">

In 3D, a pinch-out (a wedge of 11.3 degrees, under `alpha_sharp`): a
section through the medial surface, and the thickness on the bottom,
2 x tan(11.3°/2) x the distance from the tip; the rings near the sides
and the far end are flagged (their balls touch a side or the end):

 <img src="https://lanl.github.io/LaGriT/assets/images/compute_medial_axis_3d.png" width="1040">

The test suite [test/suite/test_medial_axis](https://github.com/lanl/LaGriT/tree/master/test/suite/test_medial_axis) checks every ball by brute
force (center, empty, touching, flag), the shapes whose answers are
known (a circle, a sphere, an ellipse and an ellipsoid, slabs, an
annulus and a pipe, a neck, a wedge, two materials in 2D and 3D), a
noisy slab, a resolution sweep, coordinates of UTM size, and rebuilds
each shape as the union of its kept balls.

[Return to the top](#top)

<a name="cv_check_example" style="scroll-margin-top: 90px;"></a>

<hr>

### Example: cv_check

The control volumes of seeds at the centers of a 0.25 lattice, against
blocks with a fault that lifts an interface by 0.25. Material 4 is the
layer of ghosts around the model. The seeds near the fault have been
moved by up to 0.04, which bends their faces:

```
 read / avs / seeds.inp / mo_mesh
 * the seeds connected as one material, then their own back
 cmo / addatt / mo_mesh / imt_seed / VINT / scalar / nnodes
 cmo / copyatt / mo_mesh mo_mesh / imt_seed imt1
 cmo / setatt / mo_mesh / imt / 1 0 0 / 1
 cmo / setatt / mo_mesh / itp / 1 0 0 / 0
 connect / exact
 cmo / copyatt / mo_mesh mo_mesh / imt1 imt_seed
 read / avs / surface.inp / mo_plc
 compute / cv_check / mo_mesh / mo_plc / exclude, 4 / bad_faces, mo_bad
 dump / avs / bad.inp / mo_bad
 finish
```

LaGriT prints:

```
Check how well the Voronoi cells of mo_mesh conform to the
Piecewise Linear Complex mo_plc
cv_check: the cells of mo_mesh against the surfaces mo_plc, without 776 ghosts
  cells                               1024
  Delaunay violations                    0                          OK
  negative volumes                       0                          OK
  negative coefficients                  0                          OK
  worst face off its surface          29.3 % (of its cell)          LOOK
  largest error of a volume          0.057 % (material 2)           OK
    material           cells          surfaces     difference
           1    9.004003E+00      9.000000E+00       0.0445 %
           2    6.995997E+00      7.000000E+00      -0.0572 %

  RESULT: 1 of 5 checks to look at:
    faces off the surfaces
  62 of 890 faces are off by more than 10 % of their cell's size.
  The worst is at  2.1797441E+00  5.8930112E-01  1.2379494E+00
  Nothing is thin there. Often the cells cut across small bends of the
  surface.
  Try: smaller cells there (h_ceiling, or h_factor of an hfield)
  mo_bad: 93 points, the faces beyond  0.0500 of the feature size
```

The faces beside the fault were bent on purpose, so one check is not OK. Because of it all the numbers follow below the short report, among them:

```
cv_check: the control volumes of mo_mesh against the surface mo_plc
  faces between materials: 2900, 2010 of them with zero area
  each face's largest distance   beyond 5%         beyond 10%        worst
  without the zero-area faces: 890
    over its cell's size           112 ( 12.584%)     62 (  6.966%)    0.293
    over the local feature size      93 ( 10.449%)     40 (  4.494%)    0.272
    corners from the surface: largest 7.277E-02, mean 2.012E-03
  with the zero-area faces: 2900
    over its cell's size           112 (  3.862%)     62 (  2.138%)    0.293
    over the local feature size      93 (  3.207%)     40 (  1.379%)    0.272
    corners from the surface: largest 7.277E-02, mean 6.499E-04
  worst (feature size) at  2.0021028E+00  5.9011762E-01  1.2709627E+00
    between vertices 964 and 1143 of mo_mesh
  local feature size of the surface: smallest 2.500E-01, median 6.250E-01
  over the feature size, by materials:
                without zero-area faces     with zero-area faces
  materials     faces   >5%  >10%  worst    faces   >5%  >10%  worst
   1 and   4      344     0     0  0.000     1303     0     0  0.000   ghost
   1 and   2      250    93    40  0.272      499    93    40  0.272
   2 and   4      296     0     0  0.000     1098     0     0  0.000   ghost
  material   control volumes   surface           difference
         1    9.00400326E+00    9.00000000E+00    4.45E-04
         2    6.99599674E+00    7.00000000E+00   -5.72E-04
```

![The fault, the interface between materials 1 and 2, and the 93 points of mo_bad along the fault, colored by rel_feature](figures/cv_check_example.svg)

The figures and the example's input files are made by
[figures/make_cv_check_figure.py](https://github.com/lanl/LaGriT/blob/master/docs/pages/docs/commands/figures/make_cv_check_figure.py). The test suite [test/suite/test_cv_check](https://github.com/lanl/LaGriT/tree/master/test/suite/test_cv_check)
compares every face, ratio and volume with known answers and with a
brute-force computation written independently.

[Return to the top](#top)

<a name="plc_check_example" style="scroll-margin-top: 90px;"></a>

<hr>

### Example: plc_check

Three materials: a fault lifts the interface between materials 1 and 2
by 0.25, and there is a block of material 3. The same surface is then
checked with two mistakes in it: a triangle of the interface is missing,
and the two materials of another are swapped.

```
 read / avs / surface.inp / mo_plc
 compute / plc_check / mo_plc / lines, mo_lines / corners, mo_corners &
   / patch, id_patch
 dump / avs / lines.inp / mo_lines
 dump / avs / corners.inp / mo_corners
 dump / avs / patches.inp / mo_plc
 read / avs / broken.inp / mo_broken
 compute / plc_check / mo_broken
 finish
```

LaGriT prints, for the good surface:

```
plc_check (Piecewise Linear Complex)
plc_check: the surface mo_plc, 740 triangles, 360 vertices
  no flat or double triangles, no loose or double vertices          OK
  closed around every material: 0 open edges                        OK
  the materials on both sides of the triangles agree                OK
  triangles that cross or touch: 0 pairs                            OK
  smallest angle between two triangles: 90 degrees                  OK
                               thickness (the largest ball that fits)
    material          volume       least      median     largest
           1    1.350000E+01           1           1        1.25
           2    2.150000E+01        0.25         0.5           2
           3    1.000000E+00           1           1           1
  turns of more than 30 degrees: 38 feature lines, 24 corners

  RESULT: GOOD, no problem found
  mo_lines: 150 line cells, the feature edges
  mo_corners: 24 points, the corners
  mo_plc id_patch: 19 patches
COMPUTE plc_check: Done.
```

and for the one with two mistakes:

```
plc_check (Piecewise Linear Complex)
plc_check: the surface mo_broken, 739 triangles, 360 vertices
  no flat or double triangles, no loose or double vertices          OK
  closed around every material: 3 open edges                        LOOK
  the materials on both sides of the triangles agree                LOOK
  triangles that cross or touch: 0 pairs                            OK
  smallest angle between two triangles: 90 degrees                  OK
    material          volume
           1      not closed
           2      not closed
           3    1.000000E+00
  turns of more than 30 degrees: 42 feature lines, 27 corners

  RESULT: NOT fit to mesh: open edges, materials that do not agree
COMPUTE plc_check: Done.
All the numbers of the checks:

plc_check: the surface mo_broken
  triangles: 739, vertices: 360, mean edge length 5.468E-01
  geometry
    triangles of zero area: 0
    triangles that are there twice: 0
    vertices at the same place as another: 0
    vertices on no triangle: 0
  edges
    on two triangles: 1062, on one: 3, on three or more: 30
    open edges: 3
      at  2.500000E-01  1.250000E+00  1.000000E+00, vertices 33 and 42
      at  5.000000E-01  1.250000E+00  1.000000E+00, vertices 33 and 44
      at  2.500000E-01  1.500000E+00  1.000000E+00, vertices 42 and 44
  materials
    edges where the materials do not agree: 3
      at  3.250000E+00  1.500000E+00  1.250000E+00, vertices 232 and 280
      at  3.250000E+00  1.250000E+00  1.250000E+00, vertices 232 and 277
      at  3.500000E+00  1.250000E+00  1.250000E+00, vertices 277 and 280
    material   volume            open edges
           1   not closed               3
           2   not closed               3
           3   1.00000000E+00           0
  crossing
    pairs of triangles that cross or touch: 0
  features, turns of more than  30.00 degrees
    patches: 19, feature lines: 42 (153 edges), corners: 27
    smallest angle between triangles at a feature line:  90.00 degrees
      at  0.000000E+00  2.500000E-01  0.000000E+00, vertices 1 and 2
  PROBLEM: open edges
  PROBLEM: materials that do not agree
```

![Left: the 19 patches, the feature lines and the 24 corners. Right: the interface with a triangle missing and a triangle with its materials swapped, the edges around them in red](figures/plc_check_example.svg)

Is anything in the good surface closer than 0.3? The fault moves the interface
by 0.25, and the block is 0.25 under the top:

```
 compute / plc_check / mo_plc / t_min, 0.3 / thin, mo_thin
 dump / avs / thin.inp / mo_thin
```

LaGriT says `NOT fit to mesh`, and among the numbers below the report:

```
  is anything thinner, closer or shorter than 3.0000E-01
    places that are too close: 2,   4.462 % of the surface
      at  2.895833E+00  1.187500E+00  3.000000E+00, gap 2.50E-01
        surface 0|2 to surface 2|3, area 2.84E+00
      at  2.000000E+00  6.250000E-02  1.000000E+00, gap 2.50E-01
        surface 1|2 to line 1|2, area 9.38E-01
    feature lines that are too short: 2
      at  2.000000E+00  0.000000E+00  1.125000E+00, length 2.50E-01
        line 0|1|2
      at  2.000000E+00  3.000000E+00  1.125000E+00, length 2.50E-01
        line 0|1|2
  NOT fit to mesh.
  no problem in the surfaces themselves, but they are NOT fit to mesh
  (above: places thinner than t_min)
  mo_thin: 1054 points, where it is too close or too short
```

![The interface and the block, with red dots along both edges of the fault, on top of the block and on the surface above it, and circles at the two short lines](figures/plc_check_t_min.svg)

How small do the cells have to be? A ball of radius 1 has a fold in its surface: a
thin fin, 0.12 high:

```
 read / avs / folded.inp / mo_ball
 compute / plc_check / mo_ball / h_ceiling, 0.15 / ball_size, size
 dump / avs / ball_size.inp / mo_ball
```

```
  smallest angle between two triangles: 3.82 degrees                NOTE
      at  4.802414E-17  3.457079E-02  1.057607E+00, triangles 1284 and 1285
      (a sharp wedge, or a fold: cells get very small there)
  balls for cells of h_ceiling 0.15: 3756                           NOTE
      radius: largest 0.15, half are under 0.00101, smallest 5.61E-04
       86% of them are at  1.367236E-03  9.889800E-03  1.034488E+00
           triangles 1283 and 1286 have 3.82 degrees between them
      with h_floor 0.0015              2109 balls
      with h_floor 0.005                649 balls
      with h_floor 0.015                547 balls
```

![A ball, gray but for a small spot: a dark fold with rings of orange triangles around it; and the fold from near](figures/plc_check_ball_size.svg)

86% of the balls are in the fold. Without the fold it is 485 balls for the whole surface, with all radii 0.15.
[`h_floor`](createpts/createpts_conforming_voronoi.md#h_floor) has a picture of the
cells there.

The figures and the input files are made by
[figures/make_plc_check_figure.py](https://github.com/lanl/LaGriT/blob/master/docs/pages/docs/commands/figures/make_plc_check_figure.py). The test suite [test/suite/test_plc_check](https://github.com/lanl/LaGriT/tree/master/test/suite/test_plc_check)
analyzes good and broken surfaces again with separate code and compares
everything.

[Return to the top](#top)

<a name="plc_labels_example" style="scroll-margin-top: 90px;"></a>

<hr>

### Example: plc_labels

A box of 4 x 2 x 3 with two layers. In the lower one there are a lens and a
small block. The surface is triangles only, half of them turned over:

```
 read / avs / surface.inp / mo_plc
 compute / plc_labels / mo_plc
```

LaGriT prints:

```
plc_labels: the surface mo_plc, 7104 triangles, 3535 vertices
  closed: 0 open edges                                              OK
  separate pieces of surface: 3, regions: 4
    material          volume          center x             y             z
           1    1.875000E-01     2.87500E+00   1.00000E+00   7.50000E-01
           2    1.499327E+01     2.02731E+00   1.00000E+00   9.92198E-01
           3    8.192288E-01     1.30000E+00   1.00000E+00   1.20000E+00
           4    8.000000E+00     2.00000E+00   1.00000E+00   2.50000E+00
         all    2.400000E+01
  itetclr0 and itetclr1 of mo_plc set; 0 is outside
COMPUTE plc_labels: Done.
```

Region 1 is the small block (volume 0.1875). In this model it is a hollow, so its
number becomes 0, on both kinds of sides:

```
 eltset / e_normal / itetclr0 / eq / 1
 cmo / setatt / mo_plc / itetclr0 / eltset, get, e_normal / 0
 eltset / e_other / itetclr1 / eq / 1
 cmo / setatt / mo_plc / itetclr1 / eltset, get, e_other / 0
```

Any other number is changed the same way. Give two regions the same number only
if they are one material; if they touch, the triangles between them then have
that material on both sides. Now the surface is ready:

```
 compute / plc_check / mo_plc
 createpts / conforming_voronoi / mo_vor / mo_plc / h_ceiling, 0.2 / &
   imt_id_ghost, 99
 connect / exact / noadd
 compute / cv_check / mo_vor / mo_plc / exclude, 99
```

Both checks say `RESULT: GOOD`, `cv_check` with a note: the lens is round but made of
flat triangles, and the volume of its cells is off by 1.4%. The figure in the
[description](#plc_labels) is a section through this model. It and the input files are
made by [figures/make_plc_labels_figure.py](https://github.com/lanl/LaGriT/blob/master/docs/pages/docs/commands/figures/make_plc_labels_figure.py).
The test suite [test/suite/test_plc_labels](https://github.com/lanl/LaGriT/tree/master/test/suite/test_plc_labels)
compares the regions with ones that are known from how the surfaces were made.

[Return to the top](#top)
