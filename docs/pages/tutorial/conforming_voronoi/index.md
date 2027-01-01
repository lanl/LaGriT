---
title: "From Surfaces to a Conforming Voronoi Mesh"
tags: tutorial, conforming_voronoi, condition, plc_check, cv_check, stack, fehm
---

<ul class="uk-breadcrumb">
    <li><a href="{{ "/pages/tutorial/index.html" | relative_url }}">Tutorials &amp; Examples</a></li>
    <li><span>From Surfaces to a Conforming Voronoi Mesh</span></li>
</ul>

# From Surfaces to a Conforming Voronoi Mesh

This tutorial goes the whole way from the surfaces of a geologic model to a mesh
for a control volume code such as FEHM. Every Voronoi cell of the mesh is in one
unit, and the faces of the cells lie on the contacts between the units. The model
is an invented basin, 6 km x 4 km and 1 km thick, with five units. One of them,
the shale, ends inside the model.

<img src="images/cells_3d.png" width="900" alt="The Voronoi cells of the basin with a block taken out: five units, the contacts between them smooth, and the shale ending inside the model">

*The result: 128,230 Voronoi cells, colored by unit. A block is taken out to show the
inside. Heights are drawn twice as large.*

It needs LaGriT master after December 31, 2026 (`condition`,
`createpts / conforming_voronoi` and the short reports are new since V3.4.0).

## Run it

Everything is in one file, [basin.lgi](basin.lgi). It needs no other input, takes
about 50 seconds and writes about 380 MB, most of it for ParaView:

```
lagrit < basin.lgi
```

The last lines tell whether all went well:

```
 SUMMARY
   mesh       mo_vor: 128230 cells, 21118 ghosts, 1055005 tets
   checks     plc_check GOOD, cv_check GOOD, dump / fehm GOOD
   warnings   0
   time       48 s
```

Another computer can give a few cells more or less.

The steps, and the command that matters in each:

| step | command | what comes out |
|---|---|---|
| 1. the surfaces between the units | `read / avs`, or `math` as here | sheets of triangles |
| 2. the units between them | `stack / layers`, `stack / fill`, `hextotet` | tets, each in one unit |
| 3. no thin parts | `condition / thin_units` | the same, without thin ends |
| 4. the surfaces of the units | `extract / surfmesh`, `compute / plc_check` | triangles with a unit on each side |
| 5. the vertices | `createpts / conforming_voronoi` | one vertex for each cell |
| 6. the mesh | `connect / exact / noadd` | tets |
| 7. do the cells follow the surfaces? | `compute / cv_check` | a report |
| 8. the files | `dump / fehm` | FEHM and ParaView files |

## The numbers to choose

They are at the top of the file:

```
# T_MIN: a unit thinner than this ends in a wall
define / T_MIN / 60.
# CELL_MAX: no cell is larger than this
define / CELL_MAX / 500.
```

A third one, `cells_across, 2` in step 5, says how many cells should fit across each
unit. [Change the numbers](#change) shows what they do to this model.

## Step 1. The surfaces

A model often comes as sheets: the top of each unit as a grid of heights. Here they are
made with `math`: a flat sheet of triangles with a vertex every 250 m, copied six times,
each copy bent with waves along x and y. The top of the shale, for example, is a plane
that dips to the right below the top of the sandstone. There the shale ends.

With your own sheets this step is only a `read` for each. Two things matter:

- **All sheets have the same triangles** seen from above, with vertex number *n* of one
  sheet over vertex number *n* of the others. `stack` needs that.
- They go from the lowest to the highest.

## Step 2. The units between them

```
cmo / create / mo_stack
stack / layers / avs / s0.inp,1 / s1.inp,2 / s2.inp,3 / s3.inp,4 / &
  s4.inp,5 / s5.inp,5 / pinch 0.
stack / fill / mo_pri / mo_stack
hextotet / 3 / mo_tet / mo_pri
```

The number after each file is the unit above that sheet. Where a sheet is below the one
under it, `pinch 0.` puts it on top of that one: the unit between them has no thickness
there. `stack / fill` fills the space with prisms, and `hextotet / 3` cuts each into three
tets, without new vertices. The tets without volume, where a unit has no thickness, are
taken out:

```
filter / 1,0,0
rmpoint / zero_volume / 1.e-3
rmpoint / compress
resetpts / itp
```

These tets are not the final mesh. They only say which unit is where.

## Step 3. No thin parts

The shale gets thinner and thinner until it is gone. Cells that follow both of its sides
would have to get smaller and smaller, too. So its end is cut off where it is still thick
enough for cells:

```
condition / thin_units / mo_cond / mo_tet / t_min, T_MIN
```

<img src="images/model.png" width="900" alt="A cut through the five units, and the end of the shale before and after condition: a sharp tip becomes a wall">

`condition` looks for parts thinner than `T_MIN`, 60 m, and cuts each off where the unit is
1.6 x `T_MIN` = 96 m thick. The piece goes to a neighbor, here the sandstone. **Look at the
table that it prints:**

```
condition / thin_units: mo_tet, parts thinner than 60 go to a neighbor
    unit   volume before    volume after    change
       1    7.809190E+09    7.809190E+09      0.00%
       2    3.710810E+09    3.935837E+09      6.06%
       3    2.783493E+09    2.558466E+09     -8.08%   (all to 2)
       4    4.896507E+09    4.896507E+09      0.00%
       5    3.886215E+09    3.886215E+09      0.00%
  0.97% of the model changed its unit.
```

The shale, unit 3, loses 8% of its volume. Is that acceptable for your question? If not,
use a smaller `T_MIN`. With 80 m this shale would lose 58%: it is cut at 128 m then, and
most of it is thinner than that.

## Step 4. The surfaces, and are they fit to mesh?

```
extract / surfmesh / 1,0,0 / mo_plc / mo_cond
compute / plc_check / mo_plc / t_min, T_MIN
```

`extract / surfmesh` takes the triangles between the units and around the model. Each knows
the unit on both of its sides. From here on only these surfaces count, not the tets.
`plc_check` looks at them before anything is meshed:

```
plc_check: the surface mo_plc, 5372 triangles, 2530 vertices
  no flat or double triangles, no loose or double vertices          OK
  closed around every material: 0 open edges                        OK
  the materials on both sides of the triangles agree                OK
  triangles that cross or touch: 0 pairs                            OK
  smallest angle between two triangles: 56.1 degrees                OK
  condition: nothing is thinner, closer, or shorter than t_min, 60  OK
                               thickness (the largest ball that fits)
    material          volume       least      median     largest
           1    7.809190E+09       247.7         324         400
           2    3.935837E+09       139.7       151.7       249.1
           3    2.558466E+09       92.37       121.8       219.8
           4    4.896507E+09       69.59       197.1       340.2
           5    3.886215E+09          90         163       238.4
  turns of more than 30 degrees: 56 feature lines, 32 corners

  RESULT: GOOD, fit to mesh
```

The table of the thickness helps to choose the size of the cells. At half of its
surface the shale is thicker than 122 m, so two cells across it are about 60 m each.

## Step 5. The vertices

```
createpts / conforming_voronoi / mo_vor / mo_plc / &
  h_ceiling, CELL_MAX / cells_across, 2 / t_min, T_MIN / imt_id_ghost, 99
```

This places pairs of vertices on the two sides of every contact, at the same distance from
it. The face between two such cells is then on the contact. It fills the inside of the units
with well-spaced vertices.

- `h_ceiling` is the largest size of a cell.
- `cells_across, 2` makes the cells smaller in thin units, so that about two fit across. No
  cell gets smaller than `t_min` / 2 for that reason.
- `imt_id_ghost, 99`: the vertices outside the model get this number. Their cells, the
  *ghosts*, close the cells at the sides of the model. They are not part of the mesh for the
  simulator: the commands below leave them out with `exclude, 99`.

The report says how many cells each unit has:

```
  smallest ball: radius 8.227, at  4620.3519  26.189735  515.69686
  vertices at the surfaces: 139166, inside: 10182
  60 of 139166 have no partner on the other side (cv_check shows the effect)
    material       cells     share
           1       12278      9.6%
           2       23160     18.1%
           3       28905     22.5%
           4       37070     28.9%
           5       26817     20.9%
       Total      128230
      ghosts       21118            (imt 99, outside the model)
```

Most cells are at the surfaces. `smallest ball` tells where the smallest cells are. If they
are much smaller than you want, something in the model is thin or close there.

## Step 6. The mesh

```
connect / exact / noadd
```

`exact` decides every test without tolerances, and `noadd` keeps LaGriT from adding vertices,
which would not be in pairs. Look for `all 149348 vertices connected`.

## Step 7. Do the cells follow the surfaces?

```
compute / cv_check / mo_vor / mo_plc / exclude, 99
```

```
cv_check: the cells of mo_vor against the surfaces mo_plc, without 21118 ghosts
  cells                             128230
  Delaunay violations                    0                          OK
  negative volumes                       0                          OK
  negative coefficients                  0                          OK
  worst face off its surface           2.5 % (of its cell)          OK
  largest error of a volume          0.008 % (material 5)           OK
    material           cells          surfaces     difference
           1    7.809034E+09      7.809190E+09      -0.0020 %
           2    3.935949E+09      3.935837E+09       0.0029 %
           3    2.558481E+09      2.558466E+09       0.0006 %
           4    4.896503E+09      4.896507E+09      -0.0001 %
           5    3.886541E+09      3.886215E+09       0.0084 %

  RESULT: GOOD, all 5 checks passed
```

The first three checks are about the mesh: a code such as FEHM needs all three to be 0. The
last two compare the cells with the surfaces of step 4. No face is farther from its contact
than 2.5% of the size of its cell, and every unit has its volume to 0.01%.

<img src="images/cells_cut.png" width="850" alt="A cut through the Voronoi cells: their edges follow every contact, and the wall at the end of the shale">

If a check says LOOK or NOTE, all the numbers follow with the places, and often a line that
begins with `Try:`.

## Step 8. The files

```
dump / fehm / basin / mo_vor / exclude, 99 / paraview, basin
```

- `basin.fehmn`, `basin.stor` and the `.zone` and `.area` files are for FEHM.
  See [dump / fehm](../../docs/commands/DUMP2.md).
- `basin.pvd` opens the cells and the tets in ParaView: color `basin_cells.vtu` by
  `material` or `volume`. ParaView 5 needs `/ vtu_layout, legacy` at the end of the command.
- For another code, `dump / control_volume` writes the `.stor` file and the ParaView files
  without those for FEHM. See
  [dump / control_volume](../../docs/commands/dump/DUMP_CONTROL_VOLUME.md).

<a name="change" style="scroll-margin-top: 90px;"></a>

## Change the numbers

What they do to this model (steps 1 to 7; every run ends with GOOD):

| `T_MIN` | `cells_across` | the shale loses | cells | worst face | time |
|---:|---:|---:|---:|---:|---:|
| 80 | 2 | 58% | 73,334 | 6.7% | 18 s |
| **60** | **2** | **8%** | **128,230** | **2.5%** | **31 s** |
| 60 | 3 | 8% | 208,046 | 1.6% | 49 s |
| 60 | not used | 8% | 123,971 | 8.8% | 27 s |
| 40 | 2 | 3% | 139,773 | 2.3% | 35 s |

- Start with `T_MIN` and look at the table of `condition`. What a unit loses is a decision
  about the geology, not about the mesh.
- Then choose `cells_across`. Flow across a thin unit needs more than one cell in it.
- `CELL_MAX` matters only in thick units. Here the units are thin, and it changes little.

## Your own model

| you have | start at |
|---|---|
| sheets with the same triangles | step 2 |
| tets or other cells with a unit in each (`itetclr`) | step 3; `hextotet` first if they are not tets |
| closed surfaces, without tets | step 4: [`compute / plc_labels`](../../docs/commands/COMPUTE.md#plc_labels) finds the units, then `plc_check`. `condition` needs tets, so thin ends stay and get small cells |

If something does not work, these pages say more:

- [CREATEPTS / CONFORMING_VORONOI](../../docs/commands/createpts/createpts_conforming_voronoi.md):
  the background, all options, and more examples, also in 2D
- [CONDITION](../../docs/commands/CONDITION.md): how to choose `t_min`
- [COMPUTE](../../docs/commands/COMPUTE.md): `plc_check`, `cv_check` and what their numbers mean
- [MODE](../../docs/commands/MODE.md): `mode / verbose / on` prints every detail
