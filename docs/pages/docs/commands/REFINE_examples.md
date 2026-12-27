---
title: REFINE Examples
tags: refine, examples, triangulate, smooth, recon, rivara
---

# REFINE Examples

---------

Complete examples of [**`REFINE`**](REFINE.md): copy an `input.lgi`, and any file shown with it, into an empty folder and run it there.

```
lagrit < input.lgi
```

Each one makes its own starting mesh and writes its meshes as AVS files (`.inp`), which ParaView reads.

**Delaunay.** `refine` splits cells; it does not keep a mesh Delaunay, and `smooth`, which moves vertices, does not either. Codes that use
control volumes (FEHM, PFLOTRAN, TOUGH) need a Delaunay mesh, so the examples with triangles end with one:

- **2D:** [**`recon / 0`**](RECON.md) after every `refine` and every `smooth`, and `recon / 1` at the very end. `recon / 1` adds vertices on the boundary
  where they are needed to keep every Voronoi center inside, so that no coupling coefficient is negative.
- **3D:** `recon / 0` after every `refine` and every `smooth`, and [**`connect`**](CONNECT1.md) at the very end. Finite element codes do not need the last `connect`.

| example | mesh | shows |
| :------ | :--- | :---- |
| [1. San Francisco Bay: refine, smooth, repeat](#example-1) | triangles | from an outline to a good mesh, in one step or a bit at a time |
| [2. Cape Cod: refine on a field](#example-2) | triangles | small triangles where a plume is: `constant`, `junction`, `delta` |
| [3. The Albuquerque Basin: near two wells and in a thin layer](#example-3) | triangles, three materials | `rivara` with a pset, exclusive and inclusive |
| [4. The Rio Grande: a quadtree along a river](#example-4) | quads, then triangles | small cells where a line passes, in a loop; a Delaunay mesh from a quadtree |
| [5. The Pajarito fault: an octree at a surface](#example-5) | hexes, then tets | small cells where a surface passes; splitting in x and y only; a Delaunay mesh from an octree |
| [6. Bingham Canyon: an ore body in tets](#example-6) | tets, three materials | refine, then `connect` with curved interfaces |


<a name="example-1"></a>
## 1. San Francisco Bay: refine, smooth, repeat

San Francisco Bay, closed at the Golden Gate Bridge. It includes the Carquinez Strait, Suisun Bay and the lower ends of the Sacramento and San Joaquin
Rivers: 71 km from west to east and 78 km from south to north, with wide basins, narrow straits, a river less than 1 km wide, and holes for
Angel Island and for Treasure and Yerba Buena Islands. We start with nothing but its outline: 109 corners on the shore and 10 on the islands, in km.
It is the yellow line on the satellite image. [**`triangulate`**](TRIAGN.md) fills it with triangles that use only those corners, so many are long and thin:

<img width="49%" src="figures/refine_example_1_photo.jpg" alt="Satellite image of San Francisco Bay with the outline drawn in yellow"> <img width="49%" src="figures/refine_example_1_start.svg" alt="The outline filled with 121 triangles, many long and thin">

<small>Image: Landsat 8, October 15, 2021, NASA/USGS (HLS L30 from NASA GIBS), public domain. Outline: made from Natural Earth map data, public domain,
and simplified; it is not for navigation or real work.</small>

The outline is a polygon in [UNG format](UNG2AVS.md), one corner on each line. `ung2avs` turns it into an AVS file. Read back, that is a mesh of
lines, and `triangulate` needs a mesh object for triangles, so [**`copypts`**](COPYPTS.md) copies the vertices to one. `triangulate` takes one polygon,
so each island is reached by a slit from the shore, there and back; it merges the vertices that are in the list twice.

In all the pictures the color is the smallest angle of the triangle. Red: under 20 degrees; orange: 20 to 30; blue: more than 30.

We want edges no longer than 1 km. `refine / rivara` splits the longest edge of a triangle first, until no edge is longer than that. How we get
there matters. The deck makes the same mesh three ways:

- **A. refine only:** straight to 1 km.
- **B. smooth at the end:** straight to 1 km, then `smooth`.
- **C. a bit at a time:** refine to 4 km, smooth; refine to 2 km, smooth; refine to 1 km, smooth.

`input.lgi`:

```
* San Francisco Bay: refine, smooth, repeat
*
* The outline, a polygon in UNG format (sf_bay.ung, below), and its
* vertices in a 2D mesh object
*
ung2avs / sf_bay.inp / sf_bay.ung
read / avs / sf_bay.inp / mo_outline
cmo / create / mo_bay / / / triplane
copypts / mo_bay / mo_outline
*
* Fill the outline with triangles, and give them a material
*
triangulate / counterclockwise
cmo / setatt / mo_bay / imt / 1,0,0 / 1
cmo / setatt / mo_bay / itetclr / 1,0,0 / 1
dump / avs / bay_start.inp / mo_bay
*
* The longest edge allowed: 4 x, 2 x and 1 x the target
*
define / H4 / 4.0
define / H2 / 2.0
define / H1 / 1.0
*
* A. refine only
*
cmo / copy / mo_a / mo_bay
cmo / select / mo_a
refine / rivara / / / edge / 1,0,0 / H1
recon / 0
recon / 1
quality
dump / avs / bay_a.inp / mo_a
*
* B. smooth once, at the end
*
cmo / copy / mo_b / mo_bay
cmo / select / mo_b
refine / rivara / / / edge / 1,0,0 / H1
recon / 0
smooth
recon / 0
recon / 1
quality
dump / avs / bay_b.inp / mo_b
*
* C. a bit at a time: refine, recon, smooth, recon
*
cmo / copy / mo_c / mo_bay
cmo / select / mo_c
refine / rivara / / / edge / 1,0,0 / H4
recon / 0
smooth
recon / 0
dump / avs / bay_c1.inp / mo_c
*
refine / rivara / / / edge / 1,0,0 / H2
recon / 0
smooth
recon / 0
dump / avs / bay_c2.inp / mo_c
*
refine / rivara / / / edge / 1,0,0 / H1
recon / 0
smooth
recon / 0
* the last step: nothing after it may move a vertex
recon / 1
quality
dump / avs / bay_c.inp / mo_c
*
* The Voronoi cells of C, computed by cv_dual: the FEHM coefficients,
* and the cells for ParaView (open bay_cv.pvd)
*
dump / control_volume / mo_c / stor,bay_c.stor &
     / paraview,bay_cv / vtu_format,ascii
finish
```

`sf_bay.ung`:

```
1   3.5  39.8
    8.0  40.4
    9.5  39.3
   11.6  40.3
   10.9  42.5
   11.9  42.8
   12.4  41.4
   12.3  39.9
   11.6  40.3
    9.5  39.3
   11.4  33.5
   13.2  31.4
   12.4  29.6
   10.0  28.9
   10.3  25.6
   11.4  23.2
   10.6  20.6
   13.2  18.5
   11.7  17.4
   13.0  16.1
   16.5  15.8
   18.1  14.3
   22.1  13.6
   23.3  11.1
   26.9   9.6
   26.4   7.7
   29.0   6.3
   32.5   5.5
   35.6   0.8
   37.8   0.0
   40.4   0.3
   41.2   1.7
   39.6   2.5
   38.7   5.9
   36.2   6.0
   34.5   8.0
   34.0  10.4
   31.4  14.5
   29.8  24.2
   27.1  28.3
   25.4  27.8
   22.3  30.3
   21.2  32.8
   19.5  34.9
   15.1  37.2
   15.5  41.7
   18.2  42.6
   17.6  45.7
   15.3  51.0
   10.1  50.9
   10.1  52.5
    8.1  53.8
    6.5  57.3
    9.0  56.8
    9.7  58.3
   12.4  60.3
   12.0  62.8
   14.8  61.8
   17.7  62.6
   19.9  64.3
   20.0  65.8
   22.0  67.4
   25.0  67.8
   27.9  66.8
   29.6  64.5
   32.9  64.5
   37.1  66.8
   44.3  67.6
   49.6  66.3
   54.2  66.0
   59.0  63.9
   63.6  63.1
   65.4  64.5
   63.1  66.1
   63.6  68.3
   67.9  70.7
   71.1  74.6
   70.3  75.0
   66.4  70.9
   61.5  68.3
   58.1  69.3
   54.1  67.4
   51.7  67.0
   50.5  68.0
   51.9  70.0
   46.7  69.6
   42.9  72.2
   45.4  73.8
   44.2  76.5
   39.5  76.2
   37.9  72.8
   33.7  68.0
   32.6  65.9
   30.3  66.1
   28.3  68.3
   24.7  68.5
   20.3  69.7
   17.7  73.4
    9.8  78.1
    5.9  74.9
    0.9  73.9
    2.0  69.9
    0.0  63.3
    4.6  60.9
    4.6  59.1
    1.1  58.0
    2.1  54.9
    0.1  54.4
    0.2  53.0
    5.8  48.4
    3.9  46.0
    5.3  46.7
    7.0  47.1
    7.7  46.1
    7.4  45.0
    5.5  45.1
    5.3  46.7
    3.9  46.0
    2.4  48.7
    0.7  49.4
    0.7  47.0
    2.4  45.7
    3.0  42.9
END
END
```

The three meshes in the central bay, around the islands:

<img width="900" src="figures/refine_example_1_compare.svg" alt="Part of the meshes A, B and C; A has bands of thin triangles, B a few, C almost none">

| | start | A. refine only | B. smooth at the end | C. a bit at a time |
| :--- | ---: | ---: | ---: | ---: |
| vertices | 119 | 4940 | 4878 | 3896 |
| triangles | 121 | 9082 | 9020 | 7155 |
| smallest angle, degrees | 0.3 | 1.8 | 14.9 | 21.6 |
| triangles with an angle under 20 degrees | 78 | 1217 | 68 | 0 |
| worst aspect ratio (1 is equilateral) | 0.00 | 0.03 | 0.22 | 0.48 |
| longest edge, km | 35.1 | 1.01 | 1.03 | 1.00 |
| edges not Delaunay | 34 | 0 | 0 | 0 |
| vertices added by `recon / 1` | - | 220 | 158 | 59 |

- **A** is Delaunay, but it still shows the triangles it came from: splitting a thin triangle leaves thin triangles, and `recon` can only
  choose among the vertices that are there. (Its flips can also make an edge a little longer than the 1 km that `rivara` left.)
- **B** is much better. But it has 25% more vertices than C, and `smooth` moves vertices; it cannot take any away.
- **C** has the best angles with the fewest vertices, because each `refine` starts from triangles that are already good. `recon / 1`
  also has the least left to do. The sharpest corner of the outline itself is 25 degrees, so 21.6 is close to the best there is.

How C gets there:

<img width="900" src="figures/refine_example_1_steps.svg" alt="The mesh C at the start and after each of its three rounds">

The Voronoi cells of C, one for each vertex, computed by cv_dual ([**`dump / control_volume`**](dump/DUMP_CONTROL_VOLUME.md)). In the enlarged
box the triangles are red, the edges of the Voronoi cells dark blue:

<img width="900" src="figures/refine_example_1_voronoi.svg" alt="The Voronoi cells of mesh C over the whole bay, and a box around Treasure and Yerba Buena Islands enlarged, with the triangles drawn over the cells">

These are the control volumes of FEHM, PFLOTRAN and TOUGH; `bay_c.stor` has their areas and coefficients for FEHM. Each edge of a Voronoi cell
crosses the line through two vertices at a right angle, and its length divided by the distance between them gives the coefficient. cv_dual first
checks that the mesh is Delaunay. Its report: 0 violations, 0 negative coefficients, and the areas of the 3896 cells add up to the area of the mesh.

Things to try in C:

- Repeat `smooth` and `recon / 0` three times in each round. The smallest angle goes from 21.6 to 22.9 degrees, the worst aspect ratio
  from 0.48 to 0.51.
- Use `refine / maxsize` in place of `refine / rivara`. `maxsize` splits every edge that is too long, but only once in each command, so some
  edges stay longer than asked for: here up to 1.45 km. With 2450 vertices and a smallest angle of 21.3 degrees it does well, because each
  round is a small step. From the start mesh straight to 1 km, it would need many commands.
- Leave out the last `recon / 1`. The mesh is still Delaunay, but cv_dual reports 59 negative coefficients, all from triangles on the shore whose
  Voronoi center is outside the mesh. `recon / 1` adds 59 vertices on the shore, and none is left.
- Change `H4`, `H2` and `H1` to 6, 3 and 1.5. One triangle in the river keeps an angle under 20 degrees: the river is less than 1 km wide, too
  narrow for good triangles with edges of 1.5 km.

Your numbers may differ a little from those in the table: which way an edge is flipped can depend on round-off.

<a name="example-2"></a>
## 2. Cape Cod: refine on a field

From 1936 to 1995 treated sewage was put on sand beds at a military base on Cape Cod, Massachusetts. It made a plume in the groundwater that
the U.S. Geological Survey has studied since the 1970s ([Water-Supply Paper 2218](https://pubs.usgs.gov/wsp/wsp2218)): more than 11,000 feet (3.4 km)
long, 2,500 to 3,500 feet (0.8 to 1.1 km) wide, moving south and southwest. The plume is small and Cape Cod is large, so we want small triangles only where
the concentration needs them. The plume here is a formula with about that size, place and direction. It is not data.

<img width="49%" src="figures/refine_example_2_photo.jpg" alt="Satellite image of Cape Cod with the outline in yellow and the small plume in red"> <img width="49%" src="figures/refine_example_2_mesh.svg" alt="Mesh C of Cape Cod: triangles of 2 km, and very small ones at the plume">

Left: the outline (yellow), closed along the Cape Cod Canal, and the plume (red). Right: mesh C, below. Closer, 7 km wide, the plume where the concentration
is 1 and 50, and the mesh we start from. The colors are the concentration, from 0 to 100:

<img width="49%" src="figures/refine_example_2_plume.jpg" alt="Aerial image of the plume area, beside Ashumet Pond, with the lines where the concentration is 1 and 50"> <img width="49%" src="figures/refine_example_2_start.svg" alt="The start mesh at the plume, with triangles of about half a kilometer">

<small>Images: Landsat (Global WELD, year 2000), NASA/USGS, from NASA GIBS; and USGS The National Map: Orthoimagery; both public domain. Outline: made from Natural
Earth map data, public domain, and simplified. The place of the sand beds is approximate.</small>

`refine` tests a field at the vertices. It cannot see a plume that lies between them, so the mesh is refined to 0.5 km in a box around the plume first.
Then we refine on the concentration in three ways:

- **A. constant:** the edges where the concentration is over 1 at an end. This refines the whole plume.
- **B. junction:** the edges where it crosses 1. This refines a line, the edge of the plume.
- **C. delta:** the edges along which it changes by more than 10. This refines the steep sides, and does less in each round as they are resolved.

`input.lgi`:

```
* Cape Cod: refine on a field, the concentration of a plume
*
* The outline, a polygon in UNG format. Lengths in km.
*
ung2avs / cape.inp / cape.ung
read / avs / cape.inp / mo_outline
cmo / create / mo_cape / / / triplane
copypts / mo_cape / mo_outline
triangulate / counterclockwise
cmo / setatt / mo_cape / imt / 1,0,0 / 1
cmo / setatt / mo_cape / itetclr / 1,0,0 / 1
*
* Edges no longer than 4 km, then 2 km, as in example 1
*
define / H1 / 4.0
define / H2 / 2.0
define / H3 / 0.5
refine / rivara / / / edge / 1,0,0 / H1
recon / 0
smooth
recon / 0
refine / rivara / / / edge / 1,0,0 / H2
recon / 0
smooth
recon / 0
*
* The plume is less than 1 km wide, too narrow for a mesh of 2 km. In a
* box around it, edges no longer than 0.5 km.
*
pset / p_near / geom / xyz / 1,0,0 / 10.6 11.1 -1. / 14.6 16.4 1. / 0. 0. 0.
refine / rivara / / / edge / pset,get,p_near / H3
recon / 0
smooth
recon / 0
*
* The field, and two attributes that conc.mlgi works in
*
cmo / addatt / mo_cape / conc / vdouble / scalar / nnodes
cmo / addatt / mo_cape / w_s / vdouble / scalar / nnodes
cmo / addatt / mo_cape / w_t / vdouble / scalar / nnodes
define / MO / mo_cape
infile conc.mlgi
dump / avs / plume_start.inp / mo_cape
*
* A. constant: where the concentration is over 1. With log, VALUE is
* compared with log(conc), and log(1) = 0.
*
cmo / copy / mo_a / mo_cape
define / MO / mo_a
define / METHOD / constant
define / SCALE / log
define / VALUE / 0.0
define / ROUNDS / 3
loop / do / I / 1 ROUNDS 1 / loop_end infile refine_conc.mlgi
recon / 1
infile conc.mlgi
dump / avs / plume_a.inp / mo_a
*
* B. junction: where the concentration crosses 1, the edge of the plume
*
cmo / copy / mo_b / mo_cape
define / MO / mo_b
define / METHOD / junction
define / SCALE / linear
define / VALUE / 1.0
define / ROUNDS / 3
loop / do / I / 1 ROUNDS 1 / loop_end infile refine_conc.mlgi
recon / 1
infile conc.mlgi
dump / avs / plume_b.inp / mo_b
*
* C. delta: where the concentration changes by more than 10 along an edge
*
cmo / copy / mo_c / mo_cape
define / MO / mo_c
define / METHOD / delta
define / SCALE / linear
define / VALUE / 10.0
define / ROUNDS / 8
loop / do / I / 1 ROUNDS 1 / loop_end infile refine_conc.mlgi
recon / 1
infile conc.mlgi
quality
dump / avs / plume_c.inp / mo_c
*
* The Voronoi cells of C, computed by cv_dual
*
dump / control_volume / mo_c / stor,plume_c.stor &
     / paraview,plume_cv / vtu_format,ascii
finish
```

`refine_conc.mlgi`:

```
* One round: refine MO on the field conc, by METHOD, SCALE and VALUE
*
refine / METHOD / conc / SCALE / edge / 1,0,0 / VALUE
recon / 0
*
* control = 0.5: smooth gently, so the small triangles stay together
*
smooth / position / esug / 1,0,0 / 0.5
recon / 0
*
* The vertices moved, so the field must be computed again
*
infile conc.mlgi
finish
```

`conc.mlgi`:

```
* The concentration at every vertex of MO: 100 in the middle, less than
* 1 outside the plume. w_s and w_t are the distances from the middle of
* the plume, along it (15 degrees west of south) and across it, in km.
*
cmo / select / MO
math / multiply / MO / w_s / 1,0,0 / MO / xic / -0.2588
math / multiply / MO / w_t / 1,0,0 / MO / yic / -0.9659
math / add / MO / w_s / 1,0,0 / MO / w_s / MO / w_t
math / add / MO / w_s / 1,0,0 / MO / w_s / 16.554
math / multiply / MO / w_t / 1,0,0 / MO / xic / 0.9659
math / multiply / MO / conc / 1,0,0 / MO / yic / -0.2588
math / add / MO / w_t / 1,0,0 / MO / w_t / MO / conc
math / add / MO / w_t / 1,0,0 / MO / w_t / -8.619
*
* The exponent stops at 50: smaller numbers, like 1e-318, cannot be
* read from an AVS file.
*
* conc = 100 exp( -(w_s / 1.16)**4 - (w_t / 0.22)**2 )
*
math / divide / MO / w_s / 1,0,0 / MO / w_s / 1.16
math / divide / MO / w_t / 1,0,0 / MO / w_t / 0.22
math / multiply / MO / w_s / 1,0,0 / MO / w_s / MO / w_s
math / multiply / MO / w_s / 1,0,0 / MO / w_s / MO / w_s
math / multiply / MO / w_t / 1,0,0 / MO / w_t / MO / w_t
math / add / MO / conc / 1,0,0 / MO / w_s / MO / w_t
math / min / MO / conc / 1,0,0 / MO / conc / 50.0
math / multiply / MO / conc / 1,0,0 / MO / conc / -1.0
math / exp / MO / conc / 1,0,0 / MO / conc
math / multiply / MO / conc / 1,0,0 / MO / conc / 100.0
finish
```

`cape.ung`:

```
1  17.1  30.8
    6.0  25.4
    5.2  24.7
    5.6  23.5
    3.5  20.5
    4.0  17.2
    3.9   8.7
    3.2   5.6
    1.2   3.4
    3.4   2.4
    8.6   5.9
   16.2   7.1
   18.2   8.2
   23.4  15.6
   24.4  15.3
   25.6  13.3
   27.7  14.8
   31.6  14.7
   36.4  16.3
   35.4  12.3
   38.1  15.9
   42.7  17.9
   46.7  17.9
   59.8  20.2
   63.1  19.4
   63.5  32.6
   62.8  34.1
   61.6  34.2
   59.7  33.0
   60.3  37.7
   61.0  38.2
   63.1  36.9
   64.3  37.6
   62.7  39.8
   59.5  50.4
   53.8  60.0
   48.3  63.8
   45.9  64.6
   40.1  65.0
   38.4  64.0
   37.6  62.4
   38.8  62.0
   42.3  57.6
   43.9  58.7
   43.8  59.8
   42.1  59.8
   42.3  61.1
   44.3  62.7
   46.6  62.0
   49.7  59.8
   51.4  55.0
   52.3  43.7
   53.3  44.9
   53.7  48.4
   54.9  49.1
   57.5  47.0
   59.1  46.8
   59.1  46.0
   56.2  45.2
   57.9  42.5
   58.0  35.2
   56.2  32.3
   52.2  30.4
   42.2  27.5
   35.3  23.9
   31.9  24.0
   30.2  24.4
   29.9  25.1
   31.0  25.7
   34.0  25.8
   35.3  26.3
   24.8  27.2
END
END
```

The three meshes at the plume:

<img width="900" src="figures/refine_example_2_compare.svg" alt="Meshes A, B and C at the plume: A small everywhere in it, B along its edge, C on its steep sides">

| | start | A. constant | B. junction | C. delta |
| :--- | ---: | ---: | ---: | ---: |
| vertices | 1346 | 2405 | 1596 | 3336 |
| triangles | 2474 | 4550 | 2932 | 6411 |
| triangles in the plume | 56 | 1821 | 299 | 3786 |
| shortest edge, m | 268 | 35 | 55 | 14 |
| largest error of the concentration | 37.8 | 2.2 | 55.3 | 1.7 |
| smallest angle, degrees | 17.2 | 17.7 | 17.5 | 18.2 |

The error is the difference between the formula and the values at the vertices, interpolated in each triangle. The concentration goes from 0 to 100.

- **A** and **C** follow the plume well. **B** does what it was asked: it finds the edge of the plume, and leaves the middle coarse. Use it for a contour or a
  water table.
- **Compute the field again after `smooth`.** `refine` gives a new vertex a value from the ends of its edge, and `smooth` moves vertices but not their values. After a few
  rounds the field would no longer be the plume. The last line of `refine_conc.mlgi` takes care of that.
- **Smooth gently.** Plain `smooth` makes neighbors alike, so it spreads the small triangles out into the large ones, and each round undoes most of the
  `refine` before it. With plain `smooth`, mesh A gets only 1672 vertices, and its worst error is 44.2 in place of 2.2. The fourth value of
  [**`smooth`**](SMOOTH.md), `control`, goes from 0 (plain) to 1 (nothing moves); 0.5 keeps the small triangles together and still gives good angles.
  Example 1 did not need it, because there all the triangles are to be the same size.
- cv_dual reports 0 Delaunay violations and 0 negative coefficients for C. Its Voronoi cells:

<img width="900" src="figures/refine_example_2_voronoi.svg" alt="The Voronoi cells of mesh C over Cape Cod, and a box at the south end of the plume enlarged with the triangles">

Things to try:

- Plain `smooth` in `refine_conc.mlgi`, to see the small triangles spread out.
- C with `VALUE` 5 or 20: more or fewer triangles, and a smaller or larger error.
- Your own field: read it from a file and use [**`interpolate`**](main_interpolate.md) in place of `conc.mlgi`.


<a name="example-3"></a>
## 3. The Albuquerque Basin: near two wells and in a thin layer

A cross section 7 km long and 1.5 km deep under Albuquerque, New Mexico, across the Rio Grande. Sand and gravel of the river, the alluvium, lie on the upper and
lower parts of the Santa Fe Group, which holds the city's groundwater. There are two wells. We want triangles of 200 m in most of the section, 40 m in the alluvium,
which is only 40 m thick, and 12.5 m where the wells take in water:

<img width="900" src="figures/refine_example_3_photo.jpg" alt="Aerial image of Albuquerque with the line of the section and the two wells">

<img width="900" src="figures/refine_example_3_mesh.svg" alt="The section with its three layers, small triangles in the alluvium and at the wells">

<small>Image: USGS The National Map: Orthoimagery, public domain. The layers are simplified and the wells are made up: this is an example, not a model of the
basin.</small>

`refine / rivara` with a [**`pset`**](PSET.md) refines only near the vertices of the set, and the triangles grow step by step away from it. An edge has two
ends, so there are two ways to choose the edges:

- **A. exclusive** (the default): both ends in the set.
- **B. inclusive:** one end in the set is enough.

`input.lgi`:

```
* The Albuquerque Basin: a cross section with three layers, two wells
*
* Each layer is a polygon in UNG format. x is the distance from the west
* end and y the elevation, in m. Where two layers meet, both files have
* the same corners.
*
ung2avs / alluvium.inp / alluvium.ung
read / avs / alluvium.inp / mo_line1
cmo / create / mo_1 / / / triplane
copypts / mo_1 / mo_line1
triangulate / counterclockwise
cmo / setatt / mo_1 / itetclr / 1,0,0 / 1
ung2avs / upper.inp / upper.ung
read / avs / upper.inp / mo_line2
cmo / create / mo_2 / / / triplane
copypts / mo_2 / mo_line2
triangulate / counterclockwise
cmo / setatt / mo_2 / itetclr / 1,0,0 / 2
ung2avs / lower.inp / lower.ung
read / avs / lower.inp / mo_line3
cmo / create / mo_3 / / / triplane
copypts / mo_3 / mo_line3
triangulate / counterclockwise
cmo / setatt / mo_3 / itetclr / 1,0,0 / 3
*
* One mesh of the three. filter merges the corners they share.
*
addmesh / merge / mo_12 / mo_1 / mo_2
addmesh / merge / mo_section / mo_12 / mo_3
cmo / select / mo_section
filter / 1,0,0
rmpoint / compress
*
* resetpts finds the vertices on the interfaces. The first refine gives
* them one copy for each layer, which keeps the interfaces in place.
*
resetpts / itp
dump / avs / section_start.inp / mo_section
*
* The wells, two lines in UNG format: only the part of each well that
* takes in water, which starts more than 100 m below the ground
*
ung2avs / wells.inp / wells.ung
read / avs / wells.inp / mo_wells
cmo / select / mo_section
define / RADIUS / 60.
*
* Everywhere: edges no longer than 200 m, a bit at a time
*
define / H4 / 800.
define / H2 / 400.
define / H1 / 200.
refine / rivara / / / edge / 1,0,0 / H4
recon / 0
smooth
recon / 0
refine / rivara / / / edge / 1,0,0 / H2
recon / 0
smooth
recon / 0
refine / rivara / / / edge / 1,0,0 / H1
recon / 0
smooth
recon / 0
*
* A. exclusive: 40 m in the alluvium, 12.5 m at the wells
*
cmo / copy / mo_a / mo_section
define / MO / mo_a
define / FLAG / exclusive
loop / foreach / H / 100. 50. 40. / loop_end infile near_alluvium.mlgi
loop / foreach / H / 100. 50. 25. 12.5 / loop_end infile near_wells.mlgi
recon / 1
*
* resetpts / parents: back to one vertex at each place on an interface
*
resetpts / parents
filter / 1,0,0
rmpoint / compress
resetpts / itp
quality
dump / avs / section_a.inp / mo_a
*
* B. inclusive: the same lengths
*
cmo / copy / mo_b / mo_section
define / MO / mo_b
define / FLAG / inclusive
loop / foreach / H / 100. 50. 40. / loop_end infile near_alluvium.mlgi
loop / foreach / H / 100. 50. 25. 12.5 / loop_end infile near_wells.mlgi
recon / 1
*
* resetpts / parents: back to one vertex at each place on an interface
*
resetpts / parents
filter / 1,0,0
rmpoint / compress
resetpts / itp
quality
dump / avs / section_b.inp / mo_b
*
* The Voronoi cells of B, computed by cv_dual
*
dump / control_volume / mo_b / stor,section_b.stor &
     / paraview,section_cv / vtu_format,ascii
finish
```

`near_alluvium.mlgi`:

```
* p_near: the vertices of the alluvium, material 1
*
cmo / select / MO
eltset / e_1 / itetclr / eq / 1
pset / p_near / eltset / e_1
eltset / e_1 / delete
infile refine_near.mlgi
finish
```

`near_wells.mlgi`:

```
* p_near: the vertices no farther than RADIUS from a well. facet: the
* distance to the nearest place on the lines of mo_wells, not to the
* nearest of their vertices, so two vertices are enough for a well.
*
compute / distance_field / MO / mo_wells / dist / facet
cmo / select / MO
pset / p_near / attribute / dist / 1,0,0 / le / RADIUS
cmo / DELATT / MO / dist
infile refine_near.mlgi
finish
```

`wells.ung`:

```
1
  2900  1400
  2900  1230
END
2
  4500  1330
  4500  1130
END
END
```

`refine_near.mlgi`:

```
* One round: in the vertices of the set p_near, edges no longer than H.
* FLAG = exclusive: edges with both ends in the set
* FLAG = inclusive: also edges with one end in the set
*
refine / rivara / / / edge / pset,get,p_near / H / / / FLAG
pset / p_near / delete
recon / 0
smooth / position / esug / 1,0,0 / 0.5
recon / 0
finish
```

`alluvium.ung`:

```
1   1000  1513
    1040  1473
    3200  1470
    5460  1473
    5500  1514
    4300  1512
    2800  1511
    1450  1511
    1350  1506
    1150  1506
END
END
```

`upper.ung`:

```
1      0  1190
    1800  1170
    3600  1195
    5400  1215
    7000  1250
    7000  1555
    6200  1530
    5500  1514
    5460  1473
    3200  1470
    1040  1473
    1000  1513
     600  1525
       0  1545
END
END
```

`lower.ung`:

```
1      0     0
    7000     0
    7000  1250
    5400  1215
    3600  1195
    1800  1170
       0  1190
END
END
```

Around well 1, colored by the smallest angle as in example 1 (red: under 20 degrees; orange: 20 to 30; blue: more than 30). The black lines are the interfaces, the
green line is the part of the well that takes in water:

<img width="900" src="figures/refine_example_3_compare.svg" alt="Meshes A and B around well 1; A has a row of thin triangles just below the alluvium, B only a few">

| | A. exclusive | B. inclusive |
| :--- | ---: | ---: |
| vertices | 3329 | 3889 |
| triangles | 6338 | 7453 |
| smallest angle, degrees | 7.1 | 11.3 |
| triangles with an angle under 20 degrees | 98 | 28 |
| worst aspect ratio (1 is equilateral) | 0.22 | 0.22 |
| edges not Delaunay | 0 | 0 |

- With **exclusive** the edges on the base of the alluvium are cut to 40 m, because both ends are in the set. The edges that go down from there are not, so a row of
  thin triangles hangs below the layer. **inclusive** cuts those too, and the triangles grow in both directions.
- **The distance to a well** comes from [**`compute / distance_field`**](COMPUTE.md) with `facet`. It is the distance to the line itself. Without `facet` it would be
  the distance to the nearest vertex of the line, and a well would need vertices much closer together than `RADIUS`.
- At the wells there is little difference between A and B.
- A pset is a list of vertices. `refine` makes new ones, so the set is made again in every round.
- The interfaces stay where they are, and so does the area of each layer. For that, `refine` gives every vertex on an interface one copy for each layer;
  `resetpts / parents` takes the copies out at the end, before cv_dual.
- `smooth` has `control` 0.5, for the reason in [example 2](#example-2).
- cv_dual reports 0 Delaunay violations and 0 negative coefficients for B. Its Voronoi cells:

<img width="900" src="figures/refine_example_3_voronoi.svg" alt="The Voronoi cells of mesh B in the section, and a box at the top of well 1 enlarged with the triangles">

Things to try:

- Move a well, or tilt it: change its line in `wells.ung`. Or change `RADIUS`.
- Take out the loop for the alluvium. Its triangles are then as long as 200 m in a layer of 40 m, and thin.
- Refine along a contact: use the vertices with `itp1` equal to 2, `pset / p_near / attribute / itp1 / 1,0,0 / eq / 2`.


<a name="example-4"></a>
## 4. The Rio Grande: a quadtree along a river

New Mexico, 600 km from west to east and 640 km from south to north, with a little of its neighbors. We want small cells along the rivers and large cells everywhere else: 2.5 km on the
Rio Grande (yellow on the image, red on the mesh), 5 km on the Pecos River and the Rio Chama (blue), and 40 km far from them:

<img width="49%" src="figures/refine_example_4_photo.jpg" alt="Satellite image of New Mexico with the Rio Grande drawn in yellow and the Pecos and the Rio Chama in blue"> <img width="49%" src="figures/refine_example_4_mesh.svg" alt="Quadtree mesh of New Mexico with small cells along the rivers">

<small>Image: NASA Blue Marble, from NASA GIBS, public domain. Rivers: made from Natural Earth map data, public domain, and simplified.</small>

[**`intersect_elements`**](intersectelements.md) finds the cells that a river passes through, and `refine / eltset` splits each one in four. Do that four
times and cells of 40 km become 20, 10, 5 and 2.5 km. The commands for one time are in a file of their own, `refine_object.mlgi`, and
[**`loop`**](loop.md) runs it. What it works on is set with `define`: the mesh, the river, and how many times a cell may be split.

`input.lgi`:

```
* The Rio Grande: a quadtree along a river. Lengths in km.
*
* The rivers, lines in UNG format, as line meshes
*
ung2avs / rio.inp / rio.ung
read / avs / rio.inp / mo_rio
ung2avs / trib.inp / trib.ung
read / avs / trib.inp / mo_trib
*
* The start mesh: 15 x 16 square cells of 40 km, which is 16 x 17
* vertices. itetlev counts how many times a cell has been split.
*
define / MO_QUAD / mo_quad
define / NX / 16
define / NY / 17
cmo / create / MO_QUAD / / / quad
quadxy / NX,NY / 0. 0. 0. / 600. 0. 0. / 600. 640. 0. / 0. 640. 0.
createpts / brick / xyz / NX,NY,1 / 1,0,0 / connect
cmo / setatt / MO_QUAD / imt / 1,0,0 / 1
cmo / setatt / MO_QUAD / itetclr / 1,0,0 / 1
cmo / addatt / MO_QUAD / itetlev / vint / scalar / nelements
resetpts / itp
dump / avs / quad_start.inp / MO_QUAD
*
* The Pecos River and the Rio Chama: split 3 times, to 5 km
*
define / MO_OBJ / mo_trib
define / LEVEL / 3
loop / do / I / 1 LEVEL 1 / loop_end infile refine_object.mlgi
*
* The mesh object keeps the cells that were split. tree_to_fe makes a
* copy without them, to look at or to use.
*
grid2grid / tree_to_fe / mo_step / MO_QUAD
dump / avs / quad_trib.inp / mo_step
*
* The Rio Grande: split 4 times, to 2.5 km
*
define / MO_OBJ / mo_rio
define / LEVEL / 4
loop / do / I / 1 LEVEL 1 / loop_end infile refine_object.mlgi
*
grid2grid / tree_to_fe / mo_final / MO_QUAD
dump / avs / quad_final.inp / mo_final
quality
*
* The same vertices, connected as a Delaunay mesh of triangles
*
cmo / create / mo_tri / / / triplane
copypts / mo_tri / mo_final
cmo / setatt / mo_tri / imt / 1,0,0 / 1
connect
cmo / setatt / mo_tri / itetclr / 1,0,0 / 1
resetpts / itp
recon / 1
quality
dump / avs / tri.inp / mo_tri
*
* The Voronoi cells of the triangles, computed by cv_dual: the FEHM
* coefficients, and the cells for ParaView (open tri_cv.pvd)
*
dump / control_volume / mo_tri / stor,tri.stor &
     / paraview,tri_cv / vtu_format,ascii
finish
```

`refine_object.mlgi`:

```
* Split the cells of MO_QUAD that MO_OBJ passes through, if they have
* been split fewer than LEVEL times
*
cmo / select / MO_QUAD
*
* xsect: how many lines of MO_OBJ pass through each cell
*
intersect_elements / MO_QUAD / MO_OBJ / xsect
eltset / e_obj / xsect / gt / 0
eltset / e_lev / itetlev / lt / LEVEL
eltset / e_refine / inter / e_obj e_lev
refine / eltset / eltset,get,e_refine
*
* Delete the sets, so the next time makes them again
*
eltset / e_obj / delete
eltset / e_lev / delete
eltset / e_refine / delete
finish
```

The Rio Grande. The number of a line stands alone on its row; for a polygon, as in example 1, the first corner is on the same row.

`rio.ung`:

```
1
 327.6  643.3
 325.3  629.2
 328.9  623.9
 328.5  616.0
 332.7  598.9
 331.8  582.4
 328.0  566.1
 327.9  551.6
 323.2  542.8
 308.8  534.0
 298.1  522.2
 297.3  513.4
 292.9  500.7
 287.3  491.6
 274.2  479.6
 274.5  473.2
 267.3  459.9
 265.1  450.8
 249.5  434.6
 247.9  427.4
 243.8  423.9
 239.3  415.8
 242.0  407.2
 240.0  398.1
 241.3  393.5
 237.6  385.6
 238.3  381.3
 235.4  374.2
 234.4  357.7
 229.5  336.1
 225.1  329.4
 226.6  323.3
 221.4  317.6
 224.8  281.8
 223.7  268.9
 218.6  260.1
 211.4  254.2
 211.1  250.2
 201.6  238.0
 195.9  217.5
 194.8  197.2
 190.7  196.2
 185.4  189.7
 183.5  162.3
 184.0  156.6
 191.0  143.1
 209.8  137.5
 214.1  125.3
 220.1  122.3
 225.7  114.1
 225.6  102.3
 240.5   74.7
 248.2   48.5
 258.1   39.9
 264.0   39.9
 270.4   35.3
 284.2    8.6
 303.0   -0.3
END
END
```

The Pecos River (1) and the Rio Chama (2).

`trib.ung`:

```
1
 337.0  494.8
 332.2  490.8
 329.4  476.0
 334.4  471.2
 334.4  462.4
 337.4  457.7
 351.2  448.0
 352.0  439.4
 360.6  434.9
 364.4  430.5
 369.4  431.3
 381.3  428.2
 382.8  424.3
 391.3  420.5
 398.1  422.9
 402.0  422.3
 422.8  408.1
 428.2  409.7
 426.0  395.3
 431.9  387.2
 433.0  380.2
 438.6  377.4
 443.9  367.1
 447.4  366.0
 450.3  360.6
 453.1  359.0
 451.2  353.0
 452.3  351.2
 459.7  350.2
 470.4  337.1
 473.0  328.5
 469.8  318.8
 466.9  317.2
 467.0  314.8
 461.3  308.1
 461.9  305.0
 460.0  304.3
 460.0  292.5
 463.8  287.9
 463.1  275.3
 461.4  270.0
 462.5  268.2
 455.6  248.2
 456.2  241.0
 452.5  220.4
 456.4  216.6
 457.0  206.3
 461.3  198.3
 459.5  196.2
 463.1  190.7
 461.3  186.9
 463.6  182.3
 456.2  176.6
 457.2  165.6
 460.1  163.3
 460.6  152.5
 459.6  140.5
 454.3  129.1
 457.5  123.6
 461.6  125.2
 466.3  122.9
 465.0  117.5
 471.0  117.2
 473.7  112.2
 480.2  107.7
 479.1  103.8
 484.5  104.6
 486.9   97.7
 486.1   93.8
 488.3   91.6
 489.7   92.5
 491.6   88.6
 487.1   84.3
 488.3   82.5
 485.5   78.5
 488.3   75.7
 490.1   68.2
 501.0   53.6
 504.5   55.8
 507.8   44.2
 511.7   40.3
 516.7   39.9
 523.6   35.0
 524.1   30.9
 530.9   26.7
 538.5    5.9
 557.4    4.1
 561.9   -1.9
END
2
 236.6  577.8
 237.1  566.7
 243.3  549.8
 250.6  546.9
 253.5  541.9
 259.9  542.6
 272.2  535.1
 282.1  534.7
 288.8  528.9
 291.4  522.2
 297.6  515.0
END
END
```

The start, the two steps, and the place where the Rio Chama meets the Rio Grande, between Los Alamos and Taos:

<img width="900" src="figures/refine_example_4_steps.svg" alt="The start mesh, the mesh after each of the two loops, and an enlarged part of the last one">

| | start | the Pecos and the Rio Chama | and the Rio Grande |
| :--- | ---: | ---: | ---: |
| vertices | 272 | 1188 | 3013 |
| cells | 240 | 987 | 2484 |
| cells of 40 km | 240 | 188 | 144 |
| cells of 20 km | 0 | 127 | 214 |
| cells of 10 km | 0 | 208 | 407 |
| cells of 5 km | 0 | 464 | 883 |
| cells of 2.5 km | 0 | 0 | 836 |

With 2.5 km cells everywhere the mesh would have 61440 cells.

- `refine` keeps the mesh graded: a cell is never more than twice as wide as its neighbor. When a split would break that, `refine` splits the
  neighbor too, so the cells grow step by step away from a river.
- A large cell next to two small ones has a vertex in the middle of its side. Codes for quadtree and octree grids expect that; a finite element
  code may not.
- There is no `smooth` here. It would spoil the squares.

**A Delaunay mesh from the quadtree.** Control volume codes need a Delaunay mesh, and the vertices of a quadtree are a good start for one. The end of
the deck copies them to a mesh object for triangles; [**`connect`**](CONNECT1.md) makes the triangles, `recon / 1` is the last step as always, and cv_dual
([**`dump / control_volume`**](dump/DUMP_CONTROL_VOLUME.md)) computes the Voronoi cells. In the enlarged box the triangles are red, the edges of the
Voronoi cells dark blue:

<img width="900" src="figures/refine_example_4_voronoi.svg" alt="The Voronoi cells of the quadtree vertices over New Mexico, and a box where the Rio Chama meets the Rio Grande enlarged, with the triangles drawn over the cells">

- The mesh has the 3013 vertices of the quadtree and 5926 triangles. The smallest angle is 26.6 degrees and the worst aspect ratio 0.68, because no
  square is more than twice as wide as its neighbor.
- `recon / 1` finds nothing to add here. cv_dual reports 0 violations and 0 negative coefficients.
- Away from a change of size each Voronoi cell is a square around its vertex, as wide as the cells of the quadtree. The four vertices of a square lie on one
  circle, so either diagonal is Delaunay. Its coefficient is zero, and cv_dual leaves it out of the file: 1780 of the 8938 edges, drawn in gray.

Things to try:

- Take out the whole block for the Pecos River and the Rio Chama, or give it `LEVEL` 4.
- Set `LEVEL` to 5 for the Rio Grande: cells of 1.25 km.
- Use another object. Points, lines and triangles all work as `MO_OBJ`: wells, roads, the edge of a watershed.


<a name="example-5"></a>
## 5. The Pajarito fault: an octree at a surface

The Pajarito fault runs along the west side of Los Alamos, New Mexico. It is [41 km long](https://nmgs.nmt.edu/publications/guidebooks/details.cfml?ID=16868), and the
ground on its east side has moved down. We mesh a block 16 x 16 km wide and 8 km deep with cubes of 1 km, and want cells of 0.25 km at the fault:

<img width="49%" src="figures/refine_example_5_photo.jpg" alt="Aerial image of Los Alamos and the mountains west of it, with the trace of the fault in red"> <img width="49%" src="figures/refine_example_5_view.svg" alt="The octree without the cells east of the fault: small cells along the curved, tilted surface">

The octree is shown from the southeast, without the cells on the east side of the fault, so the fault is the surface you look at.

<small>Image: USGS The National Map: Orthoimagery, public domain. The trace was drawn by eye on this image and the dip of 70 degrees is simplified: this is not a map
of the fault.</small>

This example is 3D and refines a hex mesh using octree refinement. The intersecting object is a surface (the fault), made by extruding a line with the
[**`extrude`**](extrude.md) command. Each hex that the surface passes through is split into 8, in a loop as in [example 4](#example-4).

`input.lgi`:

```
* The Pajarito fault: an octree at a surface. Lengths in km.
*
* The trace of the fault on the ground, a line in UNG format, at z = 2.4
*
ung2avs / trace.inp / trace.ung / 2.4
read / avs / trace.inp / mo_trace
*
* The fault: move the trace 12 km down, to the east at 70 degrees. A
* line moved like this makes a surface of quads.
*
extrude / mo_fault / mo_trace / const / 12.0 / volume / 0.342 0. -0.940
dump / avs / fault.inp / mo_fault
*
* The start mesh: 16 x 16 x 8 cubes of 1 km, which is 17 x 17 x 9
* vertices. itetlev counts how many times a cell has been split.
*
cmo / create / mo_a / / / hex
createpts / brick / xyz / 17,17,9 / 0. 0. -6. / 16. 16. 2. / 1,1,1
cmo / setatt / mo_a / imt / 1,0,0 / 1
cmo / setatt / mo_a / itetclr / 1,0,0 / 1
cmo / addatt / mo_a / itetlev / vint / scalar / nelements
resetpts / itp
cmo / copy / mo_b / mo_a
*
* A. split each cell at the fault in 8, twice, to 0.25 km
*
define / MO_OBJ / mo_fault
define / LEVEL / 2
define / MO_HEX / mo_a
define / HOW / 0
loop / do / I / 1 LEVEL 1 / loop_end infile refine_surface.mlgi
grid2grid / tree_to_fe / mo_octree / mo_a
dump / avs / octree_a.inp / mo_octree
*
* B. split in x and y only, in 4: the layers keep their thickness
*
define / MO_HEX / mo_b
define / HOW / 12
loop / do / I / 1 LEVEL 1 / loop_end infile refine_surface.mlgi
grid2grid / tree_to_fe / mo_flat / mo_b
dump / avs / octree_b.inp / mo_flat
*
* The vertices of A, connected as a Delaunay mesh of tets
*
cmo / create / mo_tet / / / tet
copypts / mo_tet / mo_octree
cmo / setatt / mo_tet / imt / 1,0,0 / 1
connect
cmo / setatt / mo_tet / itetclr / 1,0,0 / 1
resetpts / itp
quality
dump / avs / tet.inp / mo_tet
*
* Their Voronoi cells, computed by cv_dual
*
dump / control_volume / mo_tet / stor,tet.stor &
     / paraview,tet_cv / vtu_format,ascii
finish
```

`refine_surface.mlgi`:

```
* Split the cells of MO_HEX that MO_OBJ passes through, if they have
* been split fewer than LEVEL times. HOW is the last argument of amr:
* 0 in all directions, 12 in x and y only.
*
cmo / select / MO_HEX
*
* xsect: how many quads of MO_OBJ pass through each cell
*
intersect_elements / MO_HEX / MO_OBJ / xsect
eltset / e_obj / xsect / gt / 0
eltset / e_lev / itetlev / lt / LEVEL
eltset / e_refine / inter / e_obj e_lev
*
* The cells all of whose vertices are in the set
*
pset / p_refine / eltset / e_refine
refine / constant / imt1 / linear / element / pset,get,p_refine &
       / -1.,0.,0. / exclusive / amr HOW
*
* Delete the sets, so the next time makes them again
*
pset / p_refine / delete
eltset / e_obj / delete
eltset / e_lev / delete
eltset / e_refine / delete
finish
```

`trace.ung`:

```
1
  5.87  -0.20
  6.01   2.13
  6.13   4.27
  6.26   6.22
  6.44   7.47
  6.76   8.71
  7.02   9.78
  7.56  10.84
  8.09  12.27
  8.44  13.87
  8.71  16.20
END
END
```

A section from west to east through the middle of the block. The red line is the fault:

<img width="900" src="figures/refine_example_5_section.svg" alt="Sections of the start mesh, octree A, octree B, and the Voronoi cells of A">

| | start | A. in all directions | B. in x and y only | tets from A |
| :--- | ---: | ---: | ---: | ---: |
| vertices | 2601 | 13938 | 6598 | 13938 |
| cells | 2048 | 9993 | 4562 | 75828 |

Cubes of 0.25 km everywhere would be 131072 cells.

- **`amr 12`** is for layers. If the thickness of a layer matters, or the cells are already flat, split them only sideways. (`amr 3` splits only in z.)
- **A Delaunay mesh from the octree** is as easy as in 2D: copy the vertices, `connect`. All of them are used and none is added. The four or more vertices
  of a cube that lie on one sphere do no harm: the worst aspect ratio is 0.34. cv_dual reports 0 violations and 0 negative coefficients.
- There is no `recon / 1` in 3D: `connect` comes last.

Things to try:

- Set `LEVEL` to 3: cells of 0.125 km, 36474 in A and 9992 in B.
- Use a surface of triangles from a file as `mo_fault`: `read / avs / file.inp / mo_fault`.


<a name="example-6"></a>
## 6. Bingham Canyon: an ore body in tets

At the Bingham Canyon mine, southwest of Salt Lake City, Utah, the copper ore lies like an upside-down cup over
[a barren core](https://hero.epa.gov/hero/index.cfm/reference/details/reference_id/6864072). We make a block 6 x 6 km wide and 3 km deep with three materials: the rock around, the ore, and the
core. We want edges of 0.25 km at the ore and 0.5 km elsewhere:

<img width="49%" src="figures/refine_example_6_photo.jpg" alt="Aerial image of the open pit with two circles for the ore and the core"> <img width="49%" src="figures/refine_example_6_view.svg" alt="The tet mesh cut open: the ore shell over the core">

The circles are the outside of the ore (yellow) and of the core (red) at the bottom of the model. The mesh is cut along the section line and seen from the southeast.

<small>Image: USGS The National Map: Orthoimagery, public domain. The shape and size of the ore are simplified to two half ellipsoids: this is not a model of the
deposit.</small>

In 3D the order of the steps matters more than in 2D. `recon` does not flip across an interface, and `recon / 1` is for 2D meshes. So a mesh that has its interfaces first and is refined afterwards
is no longer Delaunay there. We do it the other way round:

1. Refine with one material, a bit at a time, with `recon / 0` and `smooth` between.
2. Take out the vertices that are very near the surfaces of the ore.
3. Give the mesh its materials, and let `connect / check_interface` make the interfaces. That is the last step.

`input.lgi`:

```
* Bingham Canyon: an ore body in tets. Lengths in km.
*
* The outside of the model
*
cmo / create / mo_a / / / tet
surface / s_box / reflect / box / 0. 0. 0. / 6. 6. 3.
region / r_all / le s_box
mregion / m_all / le s_box
*
* A grid of vertices every 0.5 km, connected. All one material for now.
* (createpts / xyz makes vertices only. With createpts / brick there
* would be hexes too, and connect must start without cells.)
*
createpts / xyz / 13,13,7 / 0. 0. 0. / 6. 6. 3. / 1,1,1
setpts
connect
settets
resetpts / itp
dump / avs / ore_start.inp / mo_a
*
* The ore is between two ellipsoids. virtual: they mark a place, and are
* not an interface of the mesh yet.
*
surface / v_out / virtual / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 1.4 1.4 2.4
surface / v_in / virtual / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 0.9 0.9 1.7
region / r_ore / le v_out and ge v_in
*
* Refine at the ore, a bit at a time, to 0.4 and then 0.25 km
*
loop / foreach / H / 0.4 0.25 / loop_end infile refine_ore.mlgi
dump / avs / ore_refined.inp / mo_a
*
* Take out the vertices within 0.05 km of the two surfaces. connect will
* put new ones on them, and there must be room.
*
surface / v_1 / virtual / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 1.45 1.45 2.45
surface / v_2 / virtual / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 1.35 1.35 2.35
surface / v_3 / virtual / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 0.95 0.95 1.75
surface / v_4 / virtual / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 0.85 0.85 1.65
region / r_near1 / le v_1 and ge v_2
region / r_near2 / le v_3 and ge v_4
pset / p_near1 / region / r_near1 / 1,0,0
pset / p_near2 / region / r_near2 / 1,0,0
pset / p_near / union / p_near1 p_near2
rmpoint / pset,get,p_near / inclusive
rmpoint / compress
*
* A new geometry with three materials, and the vertices without the tets
*
cmo / create / mo_b / / / tet
copypts / mo_b / mo_a
geometry / create / g_ore
surface / s_box / reflect / box / 0. 0. 0. / 6. 6. 3.
surface / s_out / intrface / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 1.4 1.4 2.4
surface / s_in / intrface / ellipse &
        / 2.9 2.8 0. / 3.9 2.8 0. / 2.9 3.8 0. / 0.9 0.9 1.7
region / r_host / le s_box and gt s_out
region / r_shell / le s_box and lt s_out and gt s_in
region / r_core / le s_box and lt s_in
mregion / m_host / le s_box and gt s_out
mregion / m_shell / le s_box and lt s_out and gt s_in
mregion / m_core / le s_box and lt s_in
setpts
*
* The last step for a Delaunay mesh: connect puts vertices where edges
* cross the surfaces, until no tet has two materials
*
connect / check_interface
settets
resetpts / itp
*
* Back to one vertex at each place on an interface
*
resetpts / parents
filter / 1,0,0
rmpoint / compress
resetpts / itp
quality
dump / avs / ore_final.inp / mo_b
*
* The control volumes, computed by cv_dual. hybrid: Voronoi, changed
* only at the outside of the model where a coefficient is negative
*
dump / control_volume / mo_b / stor,ore.stor / cv,hybrid &
     / paraview,ore_cv / vtu_format,ascii
finish
```

`refine_ore.mlgi`:

```
* One round: edges no longer than H at the ore
*
cmo / select / mo_a
pset / p_ore / region / r_ore / 1,0,0
refine / rivara / / / edge / pset,get,p_ore / H / / / inclusive
pset / p_ore / delete
recon / 0
smooth
recon / 0
finish
```

A section from west to east through the middle of the ore:

<img width="900" src="figures/refine_example_6_section.svg" alt="Sections of the start mesh, the refined mesh, the final mesh with three materials, and its control volumes">

| | start | 1. refined, one material | 3. connected, three materials |
| :--- | ---: | ---: | ---: |
| vertices | 1183 | 7661 | 11358 |
| tets | 5147 | 46515 | 66427 |
| faces not Delaunay | 0 | 0 | 0 |
| tets with an aspect ratio under 0.05 | 0 | 27 | 139 |
| volume of the ore, km3 (exact: 6.968) | - | - | 6.965 |
| volume of the core, km3 (exact: 2.884) | - | - | 2.873 |

- **Without step 2** `connect` still makes a mesh, but it must squeeze its new vertices in beside old ones: 1494 tets have an aspect ratio under 0.05, not 139, and
  25 vertices cannot be connected.
- **Interfaces first, refine after:** with the three materials from the start and the same two rounds, 1061 faces are not Delaunay, most of them on the interfaces, and the ore loses 2% of its
  volume, because `smooth` pulls the curved interfaces in. If you connect those vertices again, `connect` adds about 8000 more.
- **`cv, hybrid`.** With plain Voronoi cells there are 0 violations, but 220 coefficients are negative. All of them are on the outside of the model, where there is no `recon / 1` to help.
  `hybrid` changes 446 of the 66427 tets just enough, and then there are none. See
  [**`dump / control_volume`**](dump/DUMP_CONTROL_VOLUME.md).
- Finite element users do not need a Delaunay mesh. They can give the mesh its materials first, refine it, and leave out the last `connect`.

Things to try:

- Take out fewer or more vertices near the surfaces: 0.03 or 0.08 km in place of 0.05.
- Give the ore another shape: a closed surface of triangles, with `surface / s_out / intrface / sheet / mo_name`.
