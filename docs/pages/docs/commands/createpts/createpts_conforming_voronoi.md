---
title: CREATEPTS/CONFORMING_VORONOI
tags: createpts, conforming_voronoi, voronoi, control volume, fehm
---

<a name="top" style="scroll-margin-top: 90px;"></a>

# CREATEPTS/CONFORMING_VORONOI

-----------------------

Place the vertices of a mesh so that its Voronoi cells follow the surfaces of a model: every cell is in one material, and the faces of the cells lie on the surfaces between the materials.

Control volume codes such as FEHM compute on Voronoi cells and give each cell the properties of one material. With this command the control volumes have the shape of the model. It works in 3D (surfaces of triangles) and in 2D (lines).

| jump to | |
|---|---|
| [Background](#why_conforming) | what goes wrong in ordinary meshes, with numbers |
| [When to use it](#when_to_use_cvor) | and when not to |
| [Syntax](#syntax_cvor) | the command and its options |
| [The whole way](#whole_way) | from a model to the FEHM files |
| [What it does](#how_it_works) | how the vertices are placed |
| [Choosing the size](#choosing_h) | h, hfield, and how many cells to expect |
| [Good to know](#good_to_know_cvor) | the report, limits |
| [Example 1](#example_layers) | 2D: four layers, two of them pinch out |
| [Example 2](#example_tunnel) | 2D: a tunnel with a lining, near a dipping contact |
| [Example 3](#example_pinch) | 3D: a layer that pinches out, to the FEHM files |

<a name="why_conforming" style="scroll-margin-top: 90px;"></a>

## BACKGROUND

The Voronoi cell of a vertex is all the space that is nearer to it than to any other vertex. In LaGriT the usual mesh has vertices *on* the surfaces between materials. That is right for finite elements, where each tet is in one material. For control volumes it is not: the cell of a vertex on a contact is partly in one material and partly in the other, but it can have the properties of only one.

<img width="760" src="../figures/conforming_voronoi_why.svg" alt="The Voronoi cells of three meshes of two materials with a dipping contact between them. On a grid the contact is a staircase. With vertices on the contact, their cells are on both sides of it. In the conforming mesh the faces of the cells are on the contact.">

The dots are the vertices, the red line is the contact of the model, and the colors are the materials that the flow code sees.

How much does it matter? Here is steady flow across this contact, solved on the Voronoi cells of each mesh and compared with the exact head. The upper material is 10 times more conductive. The errors are shares of the range of the head.

| mesh | cells | largest error | mean error | area of the lower material (2500) |
|---|---:|---:|---:|---:|
| grid, the contact is a staircase | 231 | 1.5% | 0.2% | 2487.5 |
| vertices on the contact | 231 | 2.6% | 0.6% | 2248.0 |
| conforming | 172 | 4 x 10<sup>-13</sup>% | 9 x 10<sup>-14</sup>% | 2500.0 |

With four times as many cells the first two still have largest errors of 0.9% and 1.3%. The conforming mesh has no error but round-off, because three things hold at the contact:

- each cell is in one material, so its properties and its volume are right;
- the face between two materials is exactly on the contact;
- the line between the two vertices is square to that face, and both are at the same distance from it. That is what a two-point flux formula assumes, and it makes the harmonic mean of the two conductivities exact.

Where a contact is curved, the faces are flat pieces that follow it, and there is an error that gets smaller with the cells. For a circular lens of radius 10 that is 10 times more conductive than the rock around it, the largest error is 0.56%, 0.27% and 0.09% with `h_ceiling` 5, 2.5 and 1.25.

The idea is that of [VoroCrust](https://arxiv.org/abs/1902.08767).

[Return to the top](#top)

<a name="when_to_use_cvor" style="scroll-margin-top: 90px;"></a>

## WHEN TO USE IT

**Use it** for flow and transport on control volumes, when

- materials with very different properties meet at surfaces that do not follow a grid: dipping or folded layers, faults, lenses, intrusions, engineered parts;
- the volume of each material must be right, for storage or a mass balance for example;
- wells, tunnels or drifts are holes in the model, with a wall of their own.

**Do not use it** when

- the calculation is finite element. The vertices are *not* on the surfaces, so the tets cross them: this mesh is made for its Voronoi cells;
- the layers are flat and lie along a grid. A grid with rows of cells for each unit conforms already, with fewer cells.

**Thin parts cost cells.** The vertices near a surface must be nearer to it than to anything else in the model, so where a unit is thin the cells are small, and where a layer pinches out they get smaller and smaller ([Example 1](#example_layers) shows it). The model of [Example 3](#example_pinch) takes 457,125 cells as it was stacked, and 6,910 after [`condition / thin_units`](../CONDITION.md). Run `condition` first if the model has thin parts that the calculation does not need.

[Return to the top](#top)

<a name="syntax_cvor" style="scroll-margin-top: 90px;"></a>

## SYNTAX

<pre>
<b>createpts / conforming_voronoi</b> / mo_seeds / mo_plc /
          { <b>h_ceiling</b>, size [/ <b>cells_across</b>, n / <b>t_min</b>, distance] | <b>hfield</b>, name }
          [/ <b>h_floor</b>, size] [/ <b>imt_id_ghost</b>, n] [/ <b>seed</b>, n] [/ <b>sharp_angle</b>, degrees]
</pre>

- `mo_seeds`: the new mesh object, vertices only. It is replaced if it is there already, and it is the current mesh object afterward. `imt1` is the material of each vertex.
- `mo_plc`: the model. In 3D a surface of triangles, in 2D line cells that all have the same z. It must have the material on each side in `itetclr0` and `itetclr1` (0: outside) and close around every material. [`extract / surfmesh`](../dump/EXTRACT_SURFMESH.md) makes both kinds, from tets and from triangles. In a 3D surface that has only triangles, [`compute / plc_labels`](../COMPUTE.md#plc_labels) sets them. A section in 2D may face +z or -z by the right-hand rule (the vertices of its triangles go counterclockwise or clockwise, seen from above). `mo_plc` is not changed.
- `h_ceiling`, size: the largest size of a cell, the same everywhere. Or
- `cells_across`, n with `t_min`, distance: the size follows the thickness of the materials, so that about n cells fit across each of them, thin or thick. `h_ceiling` stays the largest size, and the smallest is `t_min` / n: give the `t_min` that the model was [conditioned](../CONDITION.md) with. See [how many cells across](#cells_across). Or
- `hfield`, name: the size from an [hfield](../HFIELD.md), small near some objects and larger away from them. One of the two must be given, not both.
- `h_floor`, size: the smallest size of a cell at a surface, less than `h_ceiling`. Details of the surface that need smaller cells are followed only roughly. Default: none, every detail is followed. See [a floor for the size](#h_floor).
- `imt_id_ghost`, n: what `imt1` is at the vertices outside the model (the [ghosts](#ghosts)). It must not be one of the materials. Default: the largest material + 1. The command prints the number; `exclude` in the commands after it needs the same one.
- `seed`, n: a whole number to start the random numbers with, default 1. The same number gives the same vertices; another one gives another mesh of the same quality.
- `sharp_angle`, degrees: where a surface turns by more than this there is a feature line, and in 2D where a line turns by more than this there is a corner. From over 0 to 50, default 25. Feature lines and corners stay sharp. See [the logic of sharp_angle](#sharp_angle_logic).

The options can come in any order.

<a name="cells_across" style="scroll-margin-top: 90px;"></a>

### How many cells across a unit

With `h_ceiling` alone a thin unit gets the 2 or 3 cells that its two surfaces need, and a thick one gets as many as fit. Flow and transport usually need more, and in every unit about as many:

```
createpts / conforming_voronoi / mo_vor / mo_plc / &
  h_ceiling, 800. / cells_across, 4 / t_min, 100. / imt_id_ghost, 99
```

At each vertex of `mo_plc` LaGriT finds the largest ball that fits into the material on each side ([`compute / medial_axis`](../COMPUTE.md#medial_axis)). The size there is the diameter of the smaller ball, over n. Away from the surfaces the size grows by 0.3 per unit of length. Nothing is assumed about layers or directions. It is as if one had given an [hfield](../HFIELD.md) with these sizes.

- **n is what half of the places have.** Along vertical lines through layers about 10 by 10 km, conditioned with `t_min` 100, `cells_across, 4` gave 4 cells across in the median. One line in ten had 3, one in ten 5 or 6.
- **The number of cells** goes up 3 to 4 times when n is doubled. A thin unit costs most: n cells across a unit of thickness T, over an area A, take about n<sup>3</sup> A / T<sup>2</sup> cells.
- **The vertices of `mo_plc` are where the thickness is measured.** They must be close enough together to show how it changes; a box with vertices at its corners only gives a WARNING, and the size is `h_ceiling`.
- Where a small piece of a unit has few vertices of its own, or three units meet, the size comes from the vertices around, and there can be fewer cells.
- [`compute / plc_check`](../COMPUTE.md#plc_check) prints a table of the thickness of each material. Look at it first to choose n and `h_ceiling`.
- [`compute / plc_check / mo_plc / h_ceiling, size`](../COMPUTE.md#ball_size) says beforehand where the cells will be small, and why.


<a name="h_floor" style="scroll-margin-top: 90px;"></a>

### A floor for the size: h_floor

Near a fold or a sharp wedge the cells get smaller and smaller, and there can be more of them in that one spot than in the rest of the model. With `h_floor` no ball gets smaller than this size, and the cells go past such a spot:

```
createpts / conforming_voronoi / mo_vor / mo_ball / h_ceiling, 0.15 / h_floor, 0.03 / imt_id_ghost, 99
```

<img width="760" src="../figures/conforming_voronoi_floor.svg" alt="Left: a ball with a thin fold that stands up from its surface. Middle: a cut through the fold without h_floor; many tiny cells fill the fold and lie under it. Right: with h_floor the cells are large and end below the fold.">

- **Look first.** [`compute / plc_check / mo_plc / h_ceiling, size`](../COMPUTE.md#ball_size) says where the small cells will be, and how many balls there would be with three different floors.
- **What it costs.** Below the floor the faces of the cells leave the surface, by less than about `h_floor`. `compute / cv_check` shows how many do, and says LOOK if it is more than a few. On a scanned fist with one fold of 2 degrees (`h_ceiling` 0.108, size 1.6) a floor of 0.01 gave 19,843 cells in 7 s, where it was 1,171,082 in 930 s. The volume was off by 0.1% both times, and no face by more than 0.3% of the model's size. But 6% of the faces were off by more than a tenth of their cell.
- **Not too small.** A floor that is as small as the fold is thick gives the worst faces there: the balls on its two sides are in each other's way. Take it several times larger.
- **Not for units that pinch out.** There the cells would end anywhere near the edge of the unit: in a model with such a unit a third to half of the faces were off by more than a tenth of their cell. [`condition / thin_units`](../CONDITION.md) ends the unit cleanly instead.
- **Surfaces that cross or touch.** Without `h_floor` the command stops there with an ERROR. With it there is a WARNING with the number of such places and the first one, and it goes on. A vertex near them can have the wrong material.

<a name="sharp_angle_logic" style="scroll-margin-top: 90px;"></a>

### The logic of sharp_angle

The angle is how much the surface turns from one facet to the next: 0 where it is flat, 90 at the edge of a cube. `sharp_angle` separates the real edges of a model from the edges that are there only because a round surface is made of flat triangles.

- An edge that turns by **more** is a feature line. Balls are centered on it, and the cells keep it sharp.
- An edge that turns by **less** is part of a smooth surface.

The default, 25, is right for most models. Use a larger angle for a round surface made of few flat sides. Each of its edges turns by 360 / (number of sides):

| sides of the circle | turn at each edge | for a smooth wall |
|---:|---:|---|
| 15 or more | 24 or less | the default, 25 |
| 8 | 45 | `sharp_angle, 50` |
| 6 | 60 | not possible: its edges are kept as real edges |

**Why not more than 50?** A ball may not reach another part of the model, for example the opposite wall of a narrow hole. For this, a facet that is turned by more than 50 degrees counts as another part, even on the same surface. If such an edge were not a feature line, no ball would be centered on it, and the balls beside it would have to get smaller and smaller toward it without ever covering it.

[Return to the top](#top)

<a name="whole_way" style="scroll-margin-top: 90px;"></a>

## THE WHOLE WAY

The tutorial [From Surfaces to a Conforming Voronoi Mesh](../../../tutorial/conforming_voronoi/index.md) does all these steps with a model of five units and explains what LaGriT prints.

| step | 3D | 2D |
|---|---|---|
| 1. the model, with materials | tets | triangles |
| 2. take out thin parts | `condition / thin_units` | `condition / thin_units` |
| 3. its surfaces | `extract / surfmesh` | `extract / surfmesh` |
| or: a surface without materials | [`compute / plc_labels`](../COMPUTE.md#plc_labels) | |
| 4. are they fit to mesh? | `compute / plc_check / t_min` | |
| **5. the vertices** | **`createpts / conforming_voronoi`** | **`createpts / conforming_voronoi`** |
| 6. the mesh | `connect / exact / noadd` | `connect / noadd` |
| 7. do the cells conform? | `compute / cv_check / ... / exclude, n` | |
| 8. the FEHM files | `dump / fehm / ... / exclude, n` | `dump / fehm / ... / exclude, n` |

[`compute / plc_check`](../COMPUTE.md#plc_check) and [`compute / cv_check`](../COMPUTE.md#cv_check) are for 3D only.

**To see the cells** in ParaView: `dump / fehm / NAME / mo_vor / exclude, n / paraview, NAME` also writes `NAME_cells.vtu`, the Voronoi cells (color by `material` or `volume`), `NAME_mesh.vtu`, the triangles or tets, and `NAME.pvd`, which opens both. `dump / control_volume ... / paraview, NAME` writes the same files. The examples below do it.

<a name="ghosts" style="scroll-margin-top: 90px;"></a>

**The ghosts.** At the boundary of the model the vertices come in pairs too, one inside and one outside, so that the outer faces of the cells are on the boundary. The ones outside are the ghosts. `connect` and `cv_check` need them, but they do not belong in the flow model: `exclude, n` leaves them out of all files. n is their number in the report.

**Connect** with the options in the table. `exact`: many of the vertices lie on common spheres, and in 3D plain `connect` can leave tets there that are not Delaunay. `noadd`: no vertices are added where tets cross the surfaces, for here they are meant to. Do not add, move or merge vertices after this command.

[Return to the top](#top)

<a name="how_it_works" style="scroll-margin-top: 90px;"></a>

## WHAT IT DOES

<img width="760" src="../figures/conforming_voronoi_disks.svg" alt="Above: disks of the same size along a contact. Each two neighbors cross in two points, one on each side of the contact. Below: the Voronoi cells of these points. The face between the two points of a pair is on the contact.">

1. **Balls on the surfaces** (in 2D: disks on the lines). They cover the corners first, then the feature lines, then the patches between them, and vertices where the surface is rough or comes to a point. A ball is not larger than `h_ceiling`, and not larger than 0.48 x the distance to the nearest *other* part of the model, so balls on two different surfaces never touch.
2. **Pairs of vertices.** Three balls that cross (in 2D: two disks) do so in two points, one on each side of the surface at the same distance from it. These are a pair of vertices, and the face between their cells is on the surface.
3. **Repair.** On curved surfaces a ball can cover a vertex of its neighbors. Then it is made smaller and the gap is filled again, for up to 20 rounds. Flat surfaces do not need this.
4. **Inside** each material: well-spaced vertices (a Poisson disk sample), as fine as the balls near the surfaces, and coarser away from them, up to `h_ceiling` or the hfield. None of them is inside a ball.

No direction, layer or box is assumed.

[Return to the top](#top)

<a name="choosing_h" style="scroll-margin-top: 90px;"></a>

## CHOOSING THE SIZE

`h_ceiling` is an upper limit. The cells are smaller wherever the model asks for it: at thin parts, near corners and feature lines, around small holes such as wells. In [Example 2](#example_tunnel) the cells are up to about 7 wide in the rock and about 0.25 in the lining of the tunnel, with only `h_ceiling, 5.` in the input.

Away from the surfaces a cell is about as wide as `h_ceiling`, or a little wider. At the surfaces it is about half as wide.

An `h_ceiling` larger than the parts of the model does not save many cells. An `h_ceiling` smaller than them takes 4 to 8 times as many cells for half the size. The model of [Example 3](#example_pinch) is 8 x 4 x 3, with units 0.4 to 2 thick:

| h_ceiling | cells | time, one core |
|---:|---:|---:|
| 1.0 | 6,511 | 0.7 s |
| 0.5 | 6,910 | 0.7 s |
| 0.25 | 12,916 | 1.1 s |
| 0.125 | 52,560 | 6.6 s |

(The time is for everything up to the connected mesh.)

**A long run shows how far it is.** Every step that takes more than about 3 seconds writes a line at each 10%, and at least every 30 seconds. A short run writes none of this. Part of a run with 484,244 vertices:

<pre>
  covering the surfaces with balls
     10% done       17908 balls
     84% done       79415 balls
    100% done      105665 balls
  repair: balls that are too large shrink, up to 20 rounds
  round  2:      100 balls,      426801 vertices
  round  4:       38 balls,      427207 vertices
  ...
  filling the inside, 3 of 3: vertices
     10% done       43188 vertices
     39% done       69554 vertices
     68% done       75029 vertices
    100% done       78127 vertices
</pre>

For small cells in one place only, use an hfield, for example near the points of a well screen, `mo_screen`:

```
hfield / create / hf / h_floor, 0.1 / h_ceiling, 5. / h_growth, 0.3
hfield / add / hf / near, mo_screen / h_value, 0.1
createpts / conforming_voronoi / mo_vor / mo_plc / hfield, hf
```

[Return to the top](#top)

<a name="good_to_know_cvor" style="scroll-margin-top: 90px;"></a>

## GOOD TO KNOW

**The report.** Look at these lines:

- `smallest ball: radius ..., at ...` (2D: `smallest disk`): how small the cells get, and where. If that is much smaller than you want, something in the model is thin or close there.
- `n of m balls are at h_floor: finer details are followed roughly`: with `h_floor`, how much of the surface asks for smaller cells.
- `... have no partner on the other side`: not there for flat surfaces. On curved ones there can be a few, and the faces there are a little off the surface. `compute / cv_check` shows how much.
- Even on flat surfaces a single face can be off by up to about 1% of a cell, in roughly one mesh of ten: where two vertices nearly coincide, one of them is dropped.
- [`mode / verbose / on`](../MODE.md) also prints how many balls are on corners, lines and surfaces, the largest radius, the rounds of repair and the `pairs half covered`.
- `pairs with the same material on both sides`: on a coarse curved surface there can be a few. If there are more than 1%, a WARNING says so: surfaces cross each other, or some triangles are inside out, and `compute / plc_check` finds out which. (A surface or line inside one material, such as a fault, gives the WARNING too. That is fine.)
- `ERROR ... mo_plc has no itetclr0 and itetclr1`: the surface has no materials. In 3D [`compute / plc_labels`](../COMPUTE.md#plc_labels) finds them.
- `the section faces -z (right-hand rule): read from that side`: only for your information, the mesh is the same.
- `ERROR ... material n of mo_plc is inside out`: by the right-hand rule its surfaces face the other way than those of the other materials.
- `ERROR ... two parts of mo_plc touch or cross without a common vertex: triangles 13 and 3`: the message shows where. The lines or triangles must share their vertices where they meet. `cross or lie on each other`: the two have a common vertex or edge, but meet somewhere else too. Both are mistakes in the model and must be mended there; `compute / plc_check` finds all such places. The numbers are those of the cells of mo_plc (2D: `line cells`).
- `ERROR ... a place in mo_plc is too narrow`: nothing touches, but a cell there would be smaller than 1e-7 of the model. The message says between which two triangles, where, and how far they are apart there: a very sharp wedge, or two surfaces that almost touch. `condition / thin_units` takes such places out of the units.
- `ERROR ... a cell would be too small`: the size asked for is less than 1e-7 of the model.
- `ERROR ... more than 2000000 balls`: the model needs far too many cells at this size. The message shows where the smallest one is.

**A mesh with far more cells than expected.** Often one small place takes most of them: a fold in a scanned surface, or a sharp wedge. [`compute / plc_check / mo_plc / h_ceiling, size`](../COMPUTE.md#ball_size) finds such places in seconds, without a mesh, and `ball_size` colors the surface by the size that it needs. Mend the place in the surface, or go past it with [`h_floor`](#h_floor).

**Small angles.** Where two surfaces meet at a small angle the cells near the edge are small. `compute / plc_check / t_min` lists the places under 15 degrees.

**Rough surfaces**, such as scanned ones, or steep points: the cells near a rough place are small. A vertex where the surface comes to a point, or is very rough, gets a ball of its own when the balls beside it need it. Stay at the default `sharp_angle`, 25. A larger one takes fewer cells, but then the cells cut across many of the small edges, and `compute / cv_check` says LOOK or gives a NOTE. If there are too many cells, smooth the surface or make its triangles larger first.

**Rounding.** On one computer the vertices are the same every time. Another computer or compiler can round differently, and then their number can differ a little. The quality is the same.

**Large coordinates** such as UTM are fine.

[Return to the top](#top)

<a name="example_layers" style="scroll-margin-top: 90px;"></a>

## EXAMPLE 1: LAYERS THAT PINCH OUT (2D)

A geologic section, 200 long and 80 high, with four units. The surfaces between them are made with `math` (`sin` and `cos`). Where a surface dips under the one below it, the unit between them is gone: units 2 and 3 pinch out, unit 2 twice.

`stack` works in 3D, so the units are first a strip of hexes, one cell wide. `extract / plane` cuts the 2D section out of it, and from there on everything is 2D. It takes about 1 second.

```
* a flat sheet of quads, 200 long and one strip (20) wide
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
```

<img width="760" src="../figures/conforming_voronoi_layers.svg" alt="Five pictures of the section. The model: units 2 and 3 get thinner and thinner until they are gone. After condition: they end in vertical walls about 8 high. The mesh: 316 Voronoi cells whose faces follow every surface. Close up of one pinch-out: without condition the cells get extremely small at the tip, with it they are all about the same size.">

- **The model:** where a unit pinches out, its thickness goes to zero at a small angle.
- **After `condition`:** each of these ends is cut off where the unit is 1.6 x 5 = 8 thick, and the thin tip belongs to a unit next to it. The surfaces themselves have not moved. Unit 2 lost 9% of its area, unit 3 lost 3%.
- **The mesh:** 316 cells. The smallest disk has a radius of 1.8.

Without `condition` the same section takes 1,050 cells, and the smallest disk has a radius of 0.01: the last two pictures. Most of the cells are then at the tips, and the smallest cells can limit the time step of a transport calculation.

The report:

```
createpts / conforming_voronoi: the lines mo_plc (2D)
  smallest disk: radius 1.787, at  186.50281  37.75074
  vertices at the lines: 306, inside: 83
    material       cells     share
           1          87     27.5%
           2          49     15.5%
           3          54     17.1%
           4         126     39.9%
       Total         316
      ghosts          73            (imt 5, outside the model)
  mo_vor: 389 vertices; now the current mesh object
CREATEPTS conforming_voronoi: Done.
```

The sheets have a vertex every 2.5, but these vertices do not decide how many cells there are. Only the shape counts, and `h_ceiling`.

[Return to the top](#top)

<a name="example_tunnel" style="scroll-margin-top: 90px;"></a>

## EXAMPLE 2: A TUNNEL WITH A LINING, NEAR A DIPPING CONTACT (2D)

A vertical section, 100 x 50, through two rocks with a dipping contact between them, and a tunnel, 6 wide and 6 high, with a lining 0.5 thick. The lining is a material of its own. The tunnel is a hole: its wall is a boundary of the model, with cell faces on it, and there are ghosts in the hole. It takes about 0.1 seconds.

```
* the outline of the tunnel, 6 wide: arched roof, walls, floor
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
```

<img width="760" src="../figures/conforming_voronoi_tunnel.svg" alt="Above: 554 Voronoi cells in a section with two rocks. The contact between them is a straight line of cell faces, and the cells get small toward the tunnel. Below: the tunnel close up. Its arched roof, walls, flat floor and corners are made of cell faces, and there are two rows of cells in the lining.">

554 cells, 182 of them in the lining, in two rows. The corners at the floor are sharp. Nothing in the input says that the cells should be small there: that follows from the thickness of the lining.

[Return to the top](#top)

<a name="example_pinch" style="scroll-margin-top: 90px;"></a>

## EXAMPLE 3: A LAYER THAT PINCHES OUT (3D)

Four sheets are stacked into three units. The middle one pinches out, along a line that runs obliquely through the model. This is the whole way, from the sheets to the FEHM files, in about 2 seconds.

```
* flat sheets of triangles, 8 x 4: the bottom, the base of unit 2, its top,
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
```

<img width="760" src="../figures/conforming_voronoi_pinch.svg" alt="Three pictures of the 6910 Voronoi cells in three units. All of them. Cut open: the front half is gone, and the cells inside are many-sided, smaller near the end of unit 2 and larger away from it. Without the upper unit: unit 2 ends in a wall that runs obliquely over unit 1. The cell faces are on the surfaces everywhere.">

The picture in the middle shows whole cells, only those of the back half: at the surfaces between the units their faces are flat and in line, and inside a unit they are as irregular as the vertices.

The end of the report:

```
  vertices at the surfaces: 8170, inside: 972
    material       cells     share
           1        2144     31.0%
           2        1782     25.8%
           3        2984     43.2%
       Total        6910
      ghosts        2232            (imt 4, outside the model)
  mo_vor: 9142 vertices; now the current mesh object
```

`compute / cv_check` finds no face more than 5% off the surfaces, and the volume of each unit is right to round-off.

The steps in the wall come from the triangles of the sheets: `condition` cuts each of them along a straight line. Without `condition` this model takes 457,125 cells and nearly a minute.

The three examples are cases cv09_layers, cv10_tunnel and cv20_pinch_out of `test/suite/test_conforming_voronoi`.

[Return to the top](#top)
