---
title: "DUMP"
tags: write output files
---

# DUMP 

--------------------------------------------

This command produces an output file from a Mesh Object. Some of the standard graphics packages are supported including AVS, GMV, ParaView (VTU), and TECPLOT. See alphabetic list below for descriptions and syntax.

## SYNTAX 

<hr>

<pre>
<b>dump</b> / file_type / file_name /[cmo_name]/

<b>dump</b> / file<b>.inp .gmv .lagrit .lg .exo .stl .ts .vtu</b> / [cmo_name]/
</pre>

The **`dump`** command is followed by a keyword `file_type` to indicate the type of file to write. `cmo_name` is the mesh object to write; without it the current mesh object is written (**`dump / lagrit`**: all). 
<br>
The second line shows the short form where `file_type` is recognized by the file name extension as listed below.


### EXTENSIONS for SHORT SYNTAX

| AVS | Exodus II | GMV | GoCAD | LaGriT | STL | VTU |
| :--- | :--- | :--- | :--- | :--- | :--- | :--- |
| [**.inp**, **.avs**](#avs) | [**.exo**](#exodus) | [**.gmv**](#gmv) | [**.ts**](#gocad) | [**.lg**, **.lagrit**](#lagrit) | [**.stl**](#stl) | [**.vtu**](#vtu) |


### ADDITIONAL FILE TYPES

|   |   |   |   |
| :--- | :--- | :--- | :--- |
| [**chad**](#chad) | [**control_volume**](#control_volume) | [**coord**](#coord) | [**datex**](#datex) |
| [**elem_adj_elem**](#elem_adj) | [**elem_adj_node**](#elem_adj) | [**fehm**](#fehm) | [**geofest**](#geofest) |
| [**geom**](#geom) | [**pflotran**](#pflotran) | [**recolor**](#recolor) | [**stor**](#stor) |
| [**tecplot**](#tecplot) | [**zone**](#zone) | [**zone_imt**](#zone) | [**zone_outside**](#zone) |


<hr>

### **`AVS`** <a name="avs"></a>

<pre>
<b>dump / avs</b> / file_name/ [cmo_name] / [iopt_points, iopt_elements, iopt_node_attributes, iopt_elem_attributes] 
</pre>

Will write the AVS UCD (Unstructured Cell Data) file format. 

**`avs`**  = **`avs3`** writes data values as real or integer depending on type, with spacing dependent on size of values, and every real (vertex coordinates, real attributes) with 17 significant digits (1pe24.16). A double written this way reads back exactly, so a dump and read changes no coordinate, also at large (UTM) coordinates. (Since V3.3.3. A vertex line is 12 characters longer than in avs2: a tet mesh file is about 5-10% larger.) Numbers below 1e-99 or from 1e100 on have their E too, as in 1.2500000000000000E-150 *(new after V3.4.0; before, 1.2500000000000000-150, which other programs cannot read)*.

**`avs2`** = the same layout with 13 significant digits for the coordinates (1pe20.12) and 12 for real attributes (e20.12): the default before V3.4.0. At x = 3.2e6 the 13th digit is 1e-6, so a dump and read moves the vertices by up to 5e-7.

**`avs1`** = old avs writes all data values as real with large spacing (larger file size), 13 significant digits. 

**`att_node`** and **`att_elem`** write reals with 17 digits as avs3 does (since V3.4.0).

`iopt values` indicate which data to write or skip, default is everything on with `iopt` values = 1 1 1 1.


For example, 

<pre>
<b>dump</b> / avs / file.inp / cmo_name

<b>dump</b> / avs / file.inp / cmo_name / 1, 1, 0, 0

<b>dump</b>/ file_name<b>.inp</b> / cmo_name
</pre>

the first line will write node coordinates, element connectivity, and node and element attributes if they exist. The second line will write node coordinates and element connectivity, but not node attributes or element attributes. 

If *`iopt_`* values = 2, or if *`iopt_points`* = 0, then the output will not be a valid AVS UCD format file. 
These options are provided to enable a user the flexiblity of writing ASCII files with desired information, and are not intended to be used with **`read/avs`** or other Applications that read AVS UCD files. A WARNING message is given for non-standard AVS output. The following describe valid *`iopt_`* values.

*`iopt_points`* is the first section listing node id and their x y z coordinates.
* = 0 Do not output node coordinate section.
* = 1 Output node coordinate information (node_id  x  y  z)
* = 2 Output node coordinates information without node number in first column (  x  y  z)

*`iopt_elements`* is the second section listing element id, material, type, node vertices.
* = 0 Do not output element connectivity information
* = 1 Output element connectivity information 
* = 3 Output points as AVS pt type for VIS applications. This is only for nodes with 0 elements.

*`iopt_node_attributes`* are the node attributes listing name, type, node_id and values for each.  
Note by default the AVS files include the mesh object node attributes imt1, itp1, icr1, and isn1        
Only integer (VINT) and real (VDOUBLE) attributes are written; a character attribute (VCHAR) is left out, also of the header (V3.4.0 and earlier listed it with no values, and **`read/avs`** could not read the file).  
* = 0 Do not output node attribute information
* = 1 Output node attribute information 
* = 2 Output node attribute information without node id in first column

*`iopt_elem_attributes`* are the node attributes listing name, type, element_id and values for each.
* iopt_values_elem = 0 Do not output element attribute information
* iopt_values_elem = 1 Output element attribute information 
* iopt_values_elem = 2 Output element attribute information without element id in first column

Note LaGriT Versions V3.30 and older have the following keyword definitions:
<pre>
avs      =  All numbers written as reals.
att_node =  Node Attributes are written as real and integer, header info lines start with #
att_elem =  Element Attributes are written as real and integer, header info lines start with #
</pre>
   

For a description of the AVS file format see the [`read/avs` command](../read_avs.md).

<br>

### **`CHAD`** <a name="chad"></a>

<pre>
<b>dump / chad</b> / file_name /[cmo_name]/ 
</pre>

Will output a file nodes, faces, and connectivity for tet, hex, pyr, or pri in CHAD format. Writes attributes imt and itp.

<br>

### **`CONTROL_VOLUME`** <a name="control_volume"></a>

<pre>
<b>dump / control_volume</b> / mo_name / keyword, value / keyword, value / ...
</pre>

Control volumes (Voronoi, median, or a hybrid between them) and their
geometric coefficients by cv_dual, written as FEHM `.stor`, PFLOTRAN
`.uge` or TOUGH `MESH` files, after checking that the mesh is valid
and Delaunay; **`attribute_cv_volume`** also puts the volumes in a
vertex attribute, and the **`ccoef_*`** keywords the smallest and
largest area, coefficient and length of each vertex's connections. The
mesh object is required. The same code now computes **`dump/stor`**,
**`dump/fehm`**, **`dump/pflotran`** and **`dump/zone_outside`** by
default: **`dump/stor`** is upgraded with some changes in behavior and
syntax (see [cv_dual OR matbld](dump/DUMP3.md#cv_dual-or-matbld)).
Every keyword: [click here for details](dump/DUMP_CONTROL_VOLUME.md).

```
dump / control_volume / mo_mesh / stor, mesh.stor / uge, mesh.uge / attribute_cv_volume
```

<br>

### **`COORD`** <a name="coord"></a>

<pre>
<b>dump / coord</b> / file_name /[cmo_name]/
</pre>

See also **`dump/fehm`**

Will output a single file with node list x,y,z values and element connectivity list in FEHM format. Files are written in FEHM format and are described by [clicking here for details](dump/DUMP3.md).

The coord file is one of a set of files written when the fehm file type is called. 

The element connectivity list (elem) is written for meshes of triangles, quads, tets or hexes, in FEHM's order: triangles and quads counterclockwise, tets with LaGriT's vertices 1 2 4 3, hexes with the top face first (LaGriT's 5 6 7 8 1 2 3 4). For other cells (prisms, pyramids, lines, a hybrid mesh) no elem list is written, and a WARNING says so. LaGriT V3.4.0 and earlier wrote an empty elem list for quads (GitHub #289), and an empty one without a WARNING for other cells.

<br>

### **`DATEX`** <a name="datex"></a>

<pre>
<b>dump / datex</b>  OR  <b>simul</b> / file_name / [cmo_name]
</pre>

will output a file with Geometry, Element, Region, Location, and Dataset in DATEX format.

<br>

### **`ELEM_ADJ_ELEM`** or **`ELEM_ADJ_NODE`** <a name="elem_adj"></a>

<pre>
<b>dump / elem_adj_elem</b> / file_name* / mo_name / [ <b>delatt</b>  OR  <b>keepatt</b>  OR  <b>attonly</b> ]
</pre>


* Option: `delatt` - Write adjacency information to an ascii file. Write list of all elements adjacent to each element. 
  * File format: `elem_number ean_num e1 e2 ... en`
* Option: `keepatt` - write file and add node attribute `ean_num` (number of elements adjacent to each node) 
* Option: `attonly` - do not write file, add node attribute `ean_num`, a dummy argument is still required in the file_name field 


<pre>
<b>dump / elem_adj_node</b> / file_name / mo_name 
</pre>

Write adjacency information to an ascii file. Write list of all elements adjacent to each node. (-99 is a boundary)

File format: `node_number number_of_adjacent_elem e1 e2 ... en` 

<br>

### **`EXO`** or **`EXODUSII`** <a name="exodus"></a>

<pre>
<b>dump / exo</b>  OR  <b>exodusii</b> / file_name / mo_name [ psets ] / [ eltsets] / [ facesets file1 file2 ... filen ] 
</pre>

Write a mesh object to a file in the Exodus II format. The keyword psets as token 5 will cause all psets (lists of vertex numbers) associated with the mesh object to be written to the ExodusII output file. 

The keyword eltsets as token 6 will cause all eltsets (lists of cell numbers) associated with the mesh object to be written to the ExodusII output file. 

If face set information is being provided from files (`file1 file2 ... filen`) the format of the file is written in AVS UCD cell attribute format. The first column is the global cell number, the second column is the local face number.


Click here for [more details on options and files that are written for ExodusII](EXODUS.md).

<br>

### **`FEHM`** <a name="fehm"></a>

<pre>
<b>dump/ fehm</b> / rootname / cmo_name / [ optional keywords ]
</pre>

Write out a series of files for the FEHM flow and transport code. The tokens after the cmo name are all optional. 

The following keyword commands are optional and can occur in any order after the cmo name.

* `ascii` or `binary`  indicate IO Mode Options for the stor file. Default is ascii.
* `scalar`,  `vector`,  `both`,  `area_scalar`,  `area_vector`, or `area_both` are Area Coefficient Options for writing stor file coefficient values. Default is scalar.
* `all`,  `graph`,  `coefs`, or  `none` are Compression Options for the stor file. Default is all.
* `delatt` or  `keepatt`  deletes or keeps CMO Attributes created to find outside zone nodes. Default is delatt.
* `hybrid` or `nohybrid` Specify whether hybrid median-Voronoi control volumes should be used. Default is nohybrid. With cv_dual (the default) `hybrid` is cv_dual's hybrid.
* `cv_dual` or `matbld` choose the code for the control volumes, the coefficients and the boundary areas. Default is cv_dual (since V3.4.0; before, matbld): the same code as [dump/control_volume](dump/DUMP_CONTROL_VOLUME.md), with `voronoi` (default), `median` or `hybrid` (cv_dual's) control volumes, zero-area connections left out (`nofilter_zero` keeps them). `matbld` gives the files LaGriT wrote before; a mesh whose cells are not all triangles or all tets goes to matbld. See [cv_dual OR matbld](dump/DUMP3.md#cv_dual-or-matbld).
* `exclude`, imt [imt ...] leaves the vertices of those materials out of every file: the ghost generators of a conforming Voronoi mesh (seeds outside the model whose Voronoi faces with the model's own seeds fall on the model's boundary). The control volumes and coefficients are computed on the whole mesh (as [dump/control_volume ... / exclude](dump/DUMP_CONTROL_VOLUME.md) does); then every file is written for the other vertices, in their order, numbered 1, 2, ... in all of them. The `.stor` leaves out every connection to a ghost; the `.fehmn` has the kept vertices, and the cells with no ghost vertex; the material, interface and multi-material zones are those of the kept vertices and cells. The outside zones are the vertices that share a face with a ghost: each such face goes to the side its normal points to most (`top` +z, `bottom` -z, `left_w` -x, `right_e` +x, `front_s` -y, `back_n` +y), and a vertex is listed in each side it has a face on, with the sum of its faces on that side (area times the unit vector from the vertex to the ghost; in 2D, length with unit thickness) in `_outside_vor.area`. Each side's vectors then add up to the side's area (see [Outside zones](dump/OUTSIDE_ZONES.md)). Needs cv_dual (triangles or tets); not with parent/child vertices. Example: `dump / fehm / model / mo / exclude, 3`.
* `paraview`, root also writes the control volumes for ParaView: `root.pvd` (open this), `root_cells.vtu` (the Voronoi cells) and `root_mesh.vtu` (the triangles or tets), the same files as [dump/control_volume ... / paraview](dump/DUMP_CONTROL_VOLUME.md) writes, without computing everything a second time. With `exclude` the ghosts are left out. `paraview_mesh, off` leaves out `root_mesh.vtu`. Needs cv_dual (triangles or tets); also for `dump / stor` and `dump / pflotran`. Example: `dump / fehm / model / mo / exclude, 3 / paraview, model`.

The default options will delete the outside node attributes and will not add attributes for the outside voronoi or median areas. 
The stor file will be written in ASCII format with scalar coefficient values with compression of area coefficient list and indices.

With `exclude`, two checks run before anything is written (see [dump/control_volume ... / exclude](dump/DUMP_CONTROL_VOLUME.md)): if any kept vertex is on the outside of the whole mesh, the excluded materials do not surround the model and nothing is written (ERROR; the keyword `exclude_force` writes anyway, with a WARNING); and the faces shared with the excluded vertices are listed as pieces (a cube with a planned hole: two, the outside and the hole's walls), each of which must be closed (a WARNING if not).

The `rootname` will be used to form full names for the files that are written:

```
rootname.fehmn              rootname_interface.zone      rootname_outside_vor.area     
rootname_material.zone      rootname_multi_mat.zone      rootname_outside.zone       rootname.stor
```

* `.fehm` - mesh coordinates and geometry ( see `dump/coord/...` command)
* `_material.zone` - node imt (material) zone lists ( see `dump/zone_imt/...` command)
* `_outside.zone` - node external boundary zone lists (see `dump/zone_outside/...` command)
* `_outside_vor.area` - node external boundary area lists (see `dump/zone_outside/...` command); `_outside_med.area` for median areas, and with `cv_dual` `_outside_hyb.area` for hybrid
* `_interface.zone` - zone lists for nodes along material interfaces 
* `_multi_mat.zone` - lists of node pairs connected across material interfaces 
* `.stor` - FEHM format file giving the voronoi (control volume) associated with each node and the sparce matrix structure

Click here for [more details on the FEHM files and options.](dump/DUMP3.md)
Click here for the [FEHM style STOR file format.](../STOR_Form.md) 

<br>

### **`GEOFEST`** <a name="geofest"></a>

<pre>
<b>dump/ geofest /</b> file_name 
</pre>

Write a file to be read by the GeoFEST, Geophysical Finite Element Simulation Tool hosted by Open Channel Foundation. The output file is ascii.

<br>

### **`GEOM`** <a name="geom"></a>

<pre>
<b>dump / geom /</b> file_name 
</pre>

will write an ascii file containing the geometry information for the current run. This information includes the region and mregion definitions and surface, names, types and definitions. 

<br>

### **`GMV`** <a name="gmv"></a>

<pre>
<b>dump / gmv /</b> file_name / [mo_name] / [<u><b>binary</b></u> or <u><b>ascii</b></u> ]

<b>dump</b>/ file_name<b>.gmv</b> / [mo_name] /
</pre>

Write a file to be read by the graphics program GMV.  The defaults are binary and current mesh object.
Use **cmo/setatt//ipolydat/no** to reduce file size. This command will keep the polygon data from being written to GMV files.

For more on GMV visit: http://www.generalmeshviewer.com

<br>

### **`GOCAD`** <a name="gocad"></a>

<pre>
<b>dump / gocad /</b> file_name 
</pre>

Write a gocad TSURF file of triangle elements.

<br>

### **`LaGriT`** <a name="lagrit"></a>

<pre>
<b>dump / lagrit /</b> file_name / [cmo_name or <u><b>-all-</b></u>] / [<u><b>binary</b></u> or <b>ascii</b>] 
</pre>

Writes a LaGriT restart file: one mesh object, or all with **-all-**, the default, with their attributes, psets and eltsets, the geometry (surfaces, regions, mregions) and the global values. [**`read / lagrit`**](../read_lagrit.md) brings them back.

Both kinds of files hold every number exactly: an ascii file has 17 digits. A run that starts from the file goes on as the first run would. Ascii files are about twice as large and can be read on every computer.

LaGriT V3.4.0 and older versions, which wrote 13 digits, can read new binary files but not new ascii files.

<br>

### **`PFLOTRAN`** <a name="pflotran"></a>

<pre>
<b>dump / pflotran</b> / file_name_root / cmo_name / 
<b>dump / pflotran</b> / file_name_root / cmo_name / nofilter_zero
<b>dump / pflotran</b> / file_name_root / cmo_name / [<b>cv_dual</b> | <b>matbld</b>] / [<b>voronoi</b> | <b>median</b> | <b>hybrid</b>] / [<b>filter_zero</b> | <b>nofilter_zero</b>]
</pre>

Write coefficient matrix (stor) style values in PFLOTRAN **.uge** format file. The default **`dump/pflotran`** command does not write zero coupling coefficients. Use the keyword nofilter_zero to include zero coupling coefficients in the file.

The .uge comes from cv_dual (the default since V3.4.0; 17 significant digits), with Voronoi (default), median or hybrid control volumes; **`matbld`** gives the file LaGriT wrote before. See [cv_dual OR matbld](dump/DUMP3.md#cv_dual-or-matbld).

The following is the format used by PFLOTRAN for **.uge** (explicit unstructured grid) file.

The first block are the list of ids of cells and the coordinates of cell centroids and the volumes of the cells. The PFLOTRAN cells are Voronoi volumes, one for each node.

```
CELLS <integer>    integer = # cells (N)
id_1  x_1  y_1  z_1 volume_1
d_2   x_2  y_2  z_2  volume_2
...
...
id_N x_N y_N z_N volume_N
```

The second block consists of a list of ids of the connecting cells (id_up, id_dn), 
coordinates of the face centroid between the two connected cells and 
areas of the faces.

```
CONNECTIONS <integer>   integer = # connections (M)
id_up_1 id_dn_1 x_1 y_1 z_1 area_1
id_up_2 id_dn_2 x_2 y_2 z_2 area_2
...
...
id_up_M id_dn_M x_M y_M z_M area_M
```

<br>

### **`RECOLOR`** <a name="recolor"></a>

<pre>
<b>dump / recolor /</b> file_name 
</pre>

This command writes the existing colormap to the specified file.  [See colormap command](COLORMAP.md)

<br>

### **`STL`** <a name="stl"></a>

<pre>
<b>dump / stl /</b> file_name / [cmo_name]

<b>dump</b> / file_name<b>.stl</b> / [cmo_name]
</pre>

Writes a mesh object of triangles in the ascii STL format (stereolithography). STL describes the outside of a solid, for example for 3D printing.

```
solid mo_tri
  facet normal   0.000000000000E+00  0.000000000000E+00 -1.000000000000E+00
    outer loop
      vertex   0.000000000000E+00  0.000000000000E+00  0.000000000000E+00
      vertex   0.000000000000E+00  5.000000000000E-01  0.000000000000E+00
      vertex   5.000000000000E-01  5.000000000000E-01  0.000000000000E+00
    endloop
  endfacet
  ...
endsolid mo_tri
```

The normal is a unit vector. It follows from the order of the vertices by the right-hand rule.

**An ERROR**, and no file: cells that are not triangles, no cells, `ndimensions_geom` not 3, a coordinate that is no number or larger than 3.4e38, a word after the mesh object. Make triangles from

- quads with [**`hextotet`**](HEXTOTE.md),
- a mesh of tets, hexes, prisms or pyramids with [**`extract / surfmesh`**](dump/EXTRACT_SURFMESH.md), and **`hextotet`** if it has quads.

**A WARNING**, and the file is written, when the surface is not the outside of a solid:

| WARNING | |
| :--- | :--- |
| `the surface is not closed` | with the number of edges that have one triangle |
| `more than two triangles meet` | at an edge, as in the surfaces between materials. Write each material as a file of its own. |
| `opposite normals` | of triangles side by side: [**`geniee / mo / 2dnormal / 1`**](GENIEE.md) turns them |
| `the normals point into the solid` | **`geniee / mo / 2dnormal / -1`** turns all |
| `triangles without area` | three vertices on a line: the normal is 0 0 0 |
| `two vertices at one place` | such triangles are left out, the others still fit together |

Many programs read STL as 4-byte reals, with 7 digits. Move a mesh with large coordinates, such as UTM, near 0 with [**`trans`**](TRANS.md) before you write it. The specification of 1989 asks for positive coordinates; programs of today do not.

See [test/suite/test_stl](https://github.com/lanl/LaGriT/tree/master/test/suite/test_stl) and the [dump examples](../demos/description_dump.md).

<br>

### **`STOR`** <a name="stor"></a>

<pre>
<b>dump / stor /</b> file_name_root / cmo_name /
[ascii  OR  binary ] / 
[scalar  OR  vector  OR  both  OR  area_scalar  OR  area_vector  OR  area_both] \
[all  OR  graph  OR  coefs  OR  none] / [hybrid  OR  nohybrid ] /
[cv_dual  OR  matbld] / [voronoi  OR  median  OR  hybrid]
</pre>

Same syntax as **`dump/fehm`** except the only output is the FEHM sparse matrix coefficient STOR file `rootname.stor`. 
File can be written in ascii or binary (fortran unformatted platform dependent). The area coefficient values can be written as scalar or vector.
The compression default is **all** which will compress both the list of area coefficients and the indices. The coefs compression, or none compression both use and older algorithm and will result in larger files and may take longer to run.
The stor file is one of a set of files written when the fehm file type is called. 
The .stor comes from cv_dual (the default since V3.4.0), with Voronoi (default), median or hybrid control volumes, zero-area connections left out (`nofilter_zero` keeps them); **`matbld`** gives the file LaGriT wrote before. See [cv_dual OR matbld](dump/DUMP3.md#cv_dual-or-matbld).
With **`exclude`**, imt [imt ...] the vertices of those materials (ghost generators) and their connections are left out, as with **`dump/fehm`**.

[Click here for further explanation of syntax options.](dump/DUMP3.md)

[Click here for the FEHM style STOR file format.](../STOR_Form.md) 

<br>

### **`TECPLOT`** <a name="tecplot"></a>

<pre>
<b>dump / tecplot /</b> file_name 
</pre>

Write a file to be read by the Tecplot graphics package.  The output file is ascii. Only node attributes are output, element attributes are ignored and not output. Tecplot does not support prism or pyramid element types so they are written as eight node, degenerate hex elements. 
The ioflag parameter is used to control if the node attributes are output or not is the AVS ioflag. The expected suffix for the file name is **.plt**. If a name is given without the **.plt** suffix, a suffix ".plt" is added. 

Output is ascii. This output format does not support output of a mesh with nodes but zero elements. If there are zero elements, a header is written but node coordinate information is not output.

<br>

### **`VTU`** <a name="vtu"></a>

<pre>
<b>dump / vtu</b> / file_name / [cmo_name] / [<b>vtu_format</b>, <u><b>binary</b></u> or <b>ascii</b>] &
     / [<b>vertex_att</b>, <u><b>on</b></u> or <b>off</b>] / [<b>cell_att</b>, <u><b>on</b></u> or <b>off</b>]

<b>dump</b> / file_name<b>.vtu</b> / [cmo_name]
</pre>

Writes the mesh object as a VTK XML unstructured grid (`.vtu`), ParaView's own format for such meshes. ParaView also reads the AVS files of **`dump/avs`**; a binary `.vtu` holds the same mesh in a file less than half the size, is written more than ten times faster and opens faster (see the table below). [**`read/vtu`**](../read_vtu.md) reads the file again.

All cell types are written (points, lines, triangles, quads, tets, pyramids, prisms, hexes), alone or together in a hybrid mesh. A mesh object that has vertices and no cells is written with one point cell per vertex, so that ParaView draws it.

The options are pairs of a keyword and a value, in any order after the mesh object:

* **`vtu_format`**, `binary` (default) or `ascii`. Both hold exactly the same numbers. `ascii` can be read and edited as text (reals with 17 significant digits); the file is about twice as large.
* **`vertex_att`**, `on` (default) or `off`: write the vertex attributes, or leave them out.
* **`cell_att`**, `on` (default) or `off`: write the cell attributes, or leave them out.

The extension `.vtu` is added to a file name without it, since ParaView chooses its reader by the extension.

**Vertex and cell numbers.** ParaView counts points and cells from 0, LaGriT counts vertices and cells from 1: the vertex ParaView calls Point ID 0 is LaGriT's vertex 1. So that a vertex or cell picked in ParaView can be found in LaGriT without adding 1, the file always holds LaGriT's own numbers too, as the point array `vertex` and the cell array `cell`. Use these, not ParaView's IDs, in a LaGriT command (for example `cmo / printatt / mo / -all- / 25,25,1` for vertex 25). They also stay right after a clip or threshold in ParaView, which numbers its points and cells anew. If the mesh object has a written attribute named `vertex` or `cell` already, that attribute is written in place of the numbers.

**Attributes.** The cell array `itetclr` (the material) is always written. The other attributes are those **`dump/avs`** writes: `ioflag` contains `a`, and the type is VINT or VDOUBLE (not VCHAR). An attribute with `log` or `asinh` interpolation is written as its log or asinh, as **`dump/avs`** does. Vector attributes, which **`dump/avs`** does not take, are written as vectors, ready for ParaView's Glyph filter. Integers are written in 4 bytes when all values of the attribute fit, else in 8; reals in 8.

**Prisms in older versions of ParaView.** The vertices of a cell are in LaGriT's order, which is VTK's for every cell type since VTK 9.7. Earlier versions of VTK took the vertices of a prism in the opposite order: a ParaView built with one of them draws the prisms correctly, but gives them negative volumes (filter Cell Size).

Time to write and size of the file for tet meshes with five vertex attributes (four integer, one real), one real cell attribute and the material (a Linux computer, one core; the times differ between computers, the sizes do not):

| | 103,823 vertices, 584,016 tets | 1,030,301 vertices, 6,000,000 tets |
|:---|:---|:---|
| **`dump/avs`** | 1.3 s, 63 MB | 13.8 s, 680 MB |
| **`dump/vtu`** (binary) | 0.09 s, 27 MB | 0.9 s, 276 MB |
| **`dump/vtu`**, `vtu_format, ascii` | 0.7 s, 52 MB | 7.6 s, 564 MB |

Examples:

```
dump / vtu / mesh.vtu / mo_mesh
dump / mesh.vtu / mo_mesh
dump / vtu / mesh.vtu / mo_mesh / vtu_format, ascii
dump / vtu / mesh.vtu / mo_mesh / vertex_att, off / cell_att, off
```

Complete input files, for every cell type and option, are in the test suite: [test/suite/test_dump_vtu](https://github.com/lanl/LaGriT/tree/master/test/suite/test_dump_vtu). Its `vt17_gallery.lgi` writes one file with every cell type side by side.

For the control volumes (Voronoi cells) of a mesh as `.vtu` files see [**`dump/control_volume`** ... / **`paraview`**](dump/DUMP_CONTROL_VOLUME.md).

<br>

### **`ZONE`** <a name="zone"></a>

<pre>
<b>dump / zone /</b> file_name/ [cmo_name] / [delatt  OR  keepatt]   [keepatt_voronoi  OR  keepatt_median] 
</pre>

Write out a set of fehm format zone files for the mesh object nodes. These include zones for mesh materials and the external faces of the mesh as described below. The keepatt option will keep node attributes that tag nodes on external mesh boundaries (see zone_outside). 

The delatt option will delete the outside attributes if they exist (the are removed by default). The area attributes for outside nodes can be created with the keepatt_voronoi or keepatt_median options (see zone_outside). 

Files are written in FEHM format and are described in the dump/fehm command by [clicking here for details.](dump/DUMP3.md)

---------------

The `file_name` is used to create names for the following 5 files:

* `file_name_material.zone` - node imt (material) zone lists (see `dump/zone_imt/...` command)
* `file_name_outside.zone` - node external boundary zone lists (see `dump/zone_outside/...` command)
* `file_name_outside_vor.area` or file_name_outside_med.area - node external boundary area lists (see `dump/zone_outside/...` command)
* `file_name_interface.zone` - zone lists for nodes along material interfaces, 0 length file if mesh is single material 
* `file_name_multi_mat.zone` - lists of node pairs connected across material interfaces, 0 length file if mesh is single material 


<pre>
<b>dump / zone_imt /</b> file_name / [cmo_name] / [ imt_value ]   
</pre>

will output only one file with name file_name_material.zone. 
It is written in FEHM zone format and are described by 
[clicking here for details.](dump/DUMP3.md)

`file_name_material.zone` is node list for each integer material (imt) value. 
If the optional fifth argument is specified as an integer, then a node list file is written only listing the nodes with the value specified by imt_value. 
For options to output PSET's as ZONE/ZONN files see [PSET](PSET.md).

The `zone_imt` file is one of a set of files written when the fehm file type is called. 

<pre>
<b>dump / zone_outside</b>  OR  <b>zone_outside_minmax /</b> file_name /[cmo_name] / 
[delatt  OR  keepatt]  [keepatt_voronoi  OR  keepatt_median] 
<b>dump / zone_outside /</b> file_name / cmo_name / ... / [cv_dual  OR  matbld] / [voronoi  OR  median  OR  hybrid]
</pre>

Write fehm zone format files that contain the outside node list and the associated outside area list. 
How a node is assigned to top, bottom, left_w, right_e, front_s or back_n for a mesh of any shape is explained in [Outside zones](dump/OUTSIDE_ZONES.md).

There are two files written: 

1. file_name_outside.zone is a node list for each of 6 possible external boundaries. 

If keepatt is specified, then 6 node based attributes are added to the mesh object with the names  **bottom**, **top**,  **right_e**, **back_n**, **front_s**, and **left_w**. A node can occur in multiple zones. For instance, a node located on a top corner of the mesh can be found in zones for top, front_s, and left_w.

* 1 = top = top = positive z direction (0,0,1) 
* 2 = bottom = bottom = negative z direction (0,0,-1) 
* 3 = left_w = left or west = negative x direction (-1,0,0) 
* 4 = front_s = front or south = negative y direction (0,-1,0) 
* 5 = right_e = right or east = positive x direction (1,0,0) 
* 6 = back_n = back or north = positive y direction (0,1,0) 


2. `file_name_outside_vor.area` is a list of Voronoi area vectors `(Ax_i,Ay_i,Az_i)` associated with each external node. 
It is written to match the node lists as written in the `outside.zone` file. Along with each outside zone tag (such as top), there is a sum of each vector for that zone. For applications such as infiltration, the z component (each 3rd value) would be used from the top zone list. 

```
00001  top   Sum VORONOI vectors:  0.5000000E+00 0.5000000E+00 0.5000000E+00
nnum
   3
  -2.500000000000E-01  -2.500000000000E-01   2.500000000000E-01   2.500000000000E-01   0.000000000000E+00   1.250000000000E-01
   0.000000000000E+00   2.500000000000E-01   1.250000000000E-01
```

If the keyword keepatt_voronoi is specified, three node attributes `(xn_varea, yn_varea, zn_varea)` representing the voronoi area are added.
If the keyword keepatt_median is specified, three node attributes `(xn_marea, yn_marea, zn_marea)` representing the median area are added and the file name will be file_name_outside_med.area. 
Note that the old version file name file_name_outside.area has area vectors computed with the median strategy.

With cv_dual (the default since V3.4.0; **`matbld`** for the areas LaGriT wrote before) the areas come from cv_dual: each outside node's area is the part of its own control volume on the boundary, from the same points as the coefficients, and the file is named by the control volumes: `file_name_outside_vor.area` (voronoi, the default), `file_name_outside_med.area` (median) or `file_name_outside_hyb.area` (hybrid). Voronoi and median equal matbld's to rounding. `keepatt_voronoi` or `keepatt_median` keeps the attributes, named by the control volumes (`xn_harea, yn_harea, zn_harea` for hybrid). See [cv_dual OR matbld](dump/DUMP3.md#cv_dual-or-matbld).

```
dump / zone_outside / file_name / cmo_name / cv_dual / hybrid
```

The option `zone_outside_minmax` is used to find the min and max external node along each row and column of a regular structured grid where the index for i, j, and k can be detirmined. The node attributes `i_index, j_index, and k_index` are created.

<a href="https://lanl.github.io/LaGriT/assets/images/zone_outside.png" target="_blank"> Click here for an image </a> showing difference between the default and the minmax options for outside nodes. 

These zone_outside files are part of a set of files written when the zone or fehm file type is called. The fehm zone format and descriptions are  in the `dump/fehm` command details. 


## EXAMPLES: ##

    dump / gmv /file_name.gmv/mo_name/
    dump / gmv /file_name.gmv/mo_name/ascii

    dump / file_name.gmv / mo_name

    dump / tecplot /file_name.plt/mo_name

    dump / lagrit /file_name.lg/-all-/binary

    dump/file_name.inp/mo_name
    dump / avs /file_name.inp/mo_name
    dump / avs /file_name.inp/mo_name/1 0 0 0 (output only node coordinates)
    dump / avs /file_name.inp/mo_name/1 1 0 0 (output node coordinates and element connectivity)
    dump / avs /file_name.inp/mo_name/0 0 0 1 (output element attributes)
    dump / avs /file_name.inp/mo_name/0 0 2 2 (output node and element attributes without node numbers as first column of output)
    dump / avs2 /file_name.inp/mo_name/1 1 1 0 (output node coordinates, element connectivity and node attributes, 13 digits)
    dump / avs3 /file_name.inp/mo_name (the same as dump / avs: 17 digits)

    dump / vtu /file_name.vtu/mo_name (binary file for ParaView: mesh, attributes, LaGriT's vertex and cell numbers)
    dump / file_name.vtu / mo_name (the same)
    dump / vtu /file_name.vtu/mo_name/vtu_format,ascii/vertex_att,off (as text, no vertex attributes)

    dump / fehm /file_root/mo_name/ (write ascii compressed STOR file and full set of fehm input files)
    dump / stor /file_root/mo_name/ (write ascii compressed STOR file)
    dump / stor /file_root/mo_name/ binary (write unformatted compressed STOR file - platform dependent)
    dump / stor /file_name/mo_name/ascii/area_scalar

    dump / zone_outside /file_root/mo_name/keepatt (write outside node zones and voronoi areas, keep outside attributes)
    dump / zone_outside /file_root/mo_name/keepatt_voronoi (write outside node zones and keep Voronoi area attributes)
    dump / zone_outside_minmax /file_root/mo_name (write outside nodes at minmax extent of each column)

    dump / zone /file_root/mo_name/ delatt keepatt_voronoi (write all FEHM zone and area files, delete the outside attributes and keep the voronoi area attributes)

    dump/ exo / file_name / mo_name
    
Write generic exodus output without any sets.

    dump/ exo / file_name / mo_name / psets

Write exodus output with point sets only.

    dump/ exo / file_name / mo_name / / eltsets

Write exodus output with element sets only.

    dump/ exo / file_name / mo_name / / / facesets

Write exodus output with face sets only. The facesets are internally calculated and defined. Note that the algorithm is computationally expensive and can take a long time to finish.

    dump/ exo / file_name / mo_name / / / facesets file1,file2,...,filen

Write exodus output with face sets only. The face sets are imported from file1, file2, ..., filen.
    
    dump/ exo / file_name / mo_name / psets / eltsets / facesets file1,file2,...,filen

Write exodus output with all psets, element sets, and face sets. The face sets are imported from file1, file2, ..., filen.


[Click here for demos](../demos/main_dump.md)
