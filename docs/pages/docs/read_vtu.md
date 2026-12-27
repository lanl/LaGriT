---
title: READ VTU
---

# read / vtu

Reads a VTK XML unstructured grid (`.vtu`), the format of [**`dump / vtu`**](commands/DUMP2.md#vtu) and of ParaView's own files, into a mesh object. The mesh object name is required, and the mesh object must be new or empty (use **addmesh / append** to join two meshes). Nothing is read, and the mesh object stays empty, when there is an ERROR.

## SYNTAX

**read / vtu** / file_name / mo_name

**read** / file_name**.vtu** / mo_name

If there is no file of the name given, the name with `.vtu` added is tried, as **dump / vtu** adds it.

## WHAT IS READ

**Cells:** points, lines, triangles, quads, tets, pyramids, prisms and hexes, alone or together (a hybrid mesh object). VTK's pixels and voxels, the cells of an image, become quads and hexes. A cell of any other type (a polygon, a polyhedron, a curved cell) is an ERROR that names the cell. The Voronoi, median and hybrid control volumes that [**dump / control_volume** / ... / **paraview**](commands/dump/DUMP_CONTROL_VOLUME.md) writes are polygons and polyhedra: they are made to be looked at, and are not read.

**Attributes:** integers of any size become VINT attributes, reals VDOUBLE. An array with three values per vertex or cell becomes a vector attribute. The arrays `itetclr`, `imt1`, `itp1`, `icr1` and `isn1` fill the mesh object's own attributes of these names. Without `itetclr` in the file every cell is material 1; without `imt1` a vertex gets the material of one of its cells; without `itp1` the point types are set from the boundary and the faces between materials, as **read / avs** does.

A WARNING tells which arrays are skipped: text, arrays with 2 or more than 3 values each, and an array whose name is another attribute of the mesh object (`xic`, for example, or a cell array with the name of a vertex attribute). A name with letters that LaGriT's commands cannot use (blanks, `/`, a digit at the start) is changed, and a line tells the new name.

**The arrays `vertex` and `cell`.** **dump / vtu** writes LaGriT's own numbers into them, because ParaView counts from 0. While they are 1, 2, 3, ... they are left out on reading. After a clip or threshold in ParaView they are not: then they are kept, as the attributes `vertex` and `cell`, and tell which vertex and cell of the mesh before the clip each one was. Vertices that ParaView added on the cut have interpolated values there, not real numbers.

**Vertices only.** A file with one point cell for each vertex and no cell data, as **dump / vtu** writes for a mesh object without cells, gives a mesh object without cells.

## FILES FROM PARAVIEW

In ParaView use **File / Save Data** with the file type for unstructured grids, `.vtu`. ASCII, binary and appended data are all read, with one exception:

* **Compressed files are not read** (an ERROR says so). Set *Compressor Type* to *None* in the dialog that follows.
* The data must be an unstructured grid. For a surface (PolyData) add the filter *Append Datasets* or *Clean to Grid* first.
* A clip can leave polygons or polyhedra; the filter *Tetrahedralize* cuts them into triangles and tets.

**Cells of negative volume.** ParaView's filters do not always write the vertices of a cell in the order that gives a positive volume. VTK before version 9.7 takes a prism the other way round: a clip in a ParaView built with it writes new prisms, and pieces of LaGriT's prisms, of negative volume. *Tetrahedralize* can write such tets too, with any version. **read / vtu** reads the cells as they are and gives a WARNING with their number.

## ROUND TRIP

A mesh written by **dump / vtu**, read by **read / vtu** and written again gives the same file, byte for byte, with every coordinate exact. What a `.vtu` file does not hold is lost, as with an AVS file: point and cell sets, the interpolation type of an attribute (one with `log` interpolation is written as its log and comes back as that), and attributes whose `ioflag` has no `a`. Use [**dump / lagrit**](commands/DUMP2.md#lagrit) to keep all of a mesh object.

Time to read a tet mesh with attributes (a Linux computer, one core):

| | 584,016 tets | 6,000,000 tets |
|:---|:---|:---|
| **read / avs** | 1.2 s | 12.2 s |
| **read / vtu** (binary) | 0.3 s | 3.5 s |
| **read / vtu** (ascii) | 0.7 s | 7.7 s |

## EXAMPLES

Read a file, and write it as an AVS file:

```
read / vtu / mesh.vtu / mo_mesh
dump / avs / mesh.inp / mo_mesh
finish
```

The part of a mesh that was kept by a clip in ParaView (saved as clip.vtu), with a new number for each cell and the old one in `cell`:

```
read / clip.vtu / mo_clip
cmo / printatt / mo_clip / cell / minmax
dump / vtu / clip_lagrit.vtu / mo_clip
finish
```

Complete input files, for every cell type and for files VTK itself wrote, are in the test suite: [test/suite/test_read_vtu](https://github.com/lanl/LaGriT/tree/master/test/suite/test_read_vtu).
