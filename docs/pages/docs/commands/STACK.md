---
title: STACK
tags: stack layers
---

# STACK


-------

**`stack / layers`** reads surfaces from files and puts them on top of each other in one mesh object of triangles or quads. **`stack / fill`** fills the space between them with prisms or hexes.

<a href="figures/stack_options.svg"><img width="980" src="figures/stack_options.svg" alt="Cuts through stacks made with the options of stack / layers"></a>

Cuts through stacks. Each material has its own color; the surfaces that were read are black, buffer layers red, refinement layers blue.


## SYNTAX

<pre>
cmo/create/ cmo_stack
<b>stack/layers</b> / [<b>avs</b> or <b>gmv</b>] / [minx, miny, maxx, maxy] / & 
  file_bot(1) [matnum] &
  file_lay(i) [matnum, refnum] &
  file_top(n) [matnum, refnum] &
  / [ <b>flip</b> ] [ <b>trunc</b> [ifile_no] ] [ <b>pinch</b> xthick ] [ <b>buffer</b> xdistance ] &
    [ <b>dpinch</b> dvalue ] [ <b>dmin</b> mvalue ] [ <b>move</b> <b>1</b> or <b>2</b> or <b>3</b> ]

<b>stack/fill</b> / cmo_3D / cmo_stack
</pre>


## stack / layers

The stack is made in the current mesh object: use **cmo / create** before. What was in it is replaced; its attributes stay.

**The surfaces** are single-valued functions z(x,y), of triangles only or of quads only. The first file is the bottom, the last file the top. They must fit to each other:

- the same number of vertices and cells;
- the same x and y for each vertex, to 1/10000 of the size of the surface;
- the same vertices in each cell. The cells can begin at another vertex, or go the other way around: the stack has the cells of the first file.

If they do not fit, or a word is wrong, an ERROR says why. No stack is made then, and the current mesh object does not change.

**avs** or **gmv** is the type of the files, default avs.

`minx, miny, maxx, maxy`: only the cells inside this box are used.

`matnum`, an integer after the file name, is the material number (itetclr) of the unit above the surface, whatever itetclr the file has. 

- If some files have no number, they get their place in the list: 1, 2, 3 ...
- If no file has a number, the cells keep the itetclr of the files. With **`buffer`** they are numbered 1, 2, 3 ... also then.

`refnum`, a second integer, is the number of refinement layers between this surface and the one below. They divide the unit in equal parts. The first file has none.

The lower of two surfaces that cross truncates the upper one.

### Options

The options come after the files.

**`flip`** turns the cells so that their normals point up. Without it a WARNING tells if they point down; the prisms or hexes are then inside out.

**`trunc`** `ifile_no`: surface number `ifile_no` truncates all surfaces below it. This is commonly done with the topography. Without a number the last (top) surface truncates.

**`pinch`** `xthick`: where a layer is less than `xthick` above the layer below it, it is put on it. The default is 0: this happens only where they cross.

Where a layer is pinched it still goes from a finite thickness to zero, within one element, and the surfaces meet at an angle there. To end thin layers in a wall instead, use [`condition / thin_units`](CONDITION.md#pinch_out) on the tet mesh.

**`buffer`** `xdistance` adds two layers to each surface, `xdistance` below and above it, but not to the bottom and the top surface. Where a unit is not thicker than `xdistance`, the buffer is in the middle of the unit. `pinch` must not be larger than `xdistance`.

**`dpinch`** `dvalue`, **`dmin`** `mvalue` work on the finished stack, buffers and refinement layers included, one column of vertices after the other:
```
 a distance between two layers <= dvalue becomes 0
 another distance < mvalue becomes mvalue
```
The bottom and the top stay. `dvalue` must not be larger than `mvalue`; the default of both is 0. `mvalue` times the number of layers less one must not be more than the height of any column. These options are often used with `buffer`, to help elements to follow the interfaces.

**`move`** tells where the length comes from, or goes to: **1** half from above and half from below, **2** from above, **3** from below (default).

### Attributes of the stack

- **nlayers** is the number of layers, buffers and refinement layers included.
- **nnperlayer** and **neperlayer** are the numbers of vertices and cells in each layer.
- **layertyp**, for each vertex: -1 bottom, -2 top, 0 the other surfaces that were read, 1 buffer, 2 refinement layer.

**`stack / fill`** needs the first two. Do not remove vertices or cells between **`stack / layers`** and **`stack / fill`**.


## stack / fill

makes the mesh object `cmo_3D`, prisms from triangles and hexes from quads. It can have the name of the stack. A cell has the itetclr of the surface below it; a vertex has the imt of the cells above it, at the top of those below it. Where layers are pinched, cells have no volume.

[**`hextotet`**]() makes tets from the result.

<hr>

## EXAMPLES

```
cmo/create/cmo_stack
stack/layers/avs/ fsrf5.inp 1/ fsrf09.inp 2/ fsrf44.inp 2 /flip/pinch 1.0
stack/fill/ mo_prism / cmo_stack
```
This command will read 3 triangulated surface files, flip the normal from down to up, and pinch layers less than 1.0 meter apart. When
 filled, this mesh will be two prism elements thick in the z direction.
<br>
 A surface is assigned the material number that follows it in the command. When the surfaces are filled, a cell gets the itetclr of the
 surface below it, and a vertex the imt of the cells above it. So vertices on fsrf5.inp have the imt 1, vertices on fsrf09.inp and
 above it the imt 2.
<br>
The prism mesh will have a bottom layer of material 1 and a top layer of material 2.

 
```
cmo/create/cmo_stack
stack/layers/avs / fsrf5.inp 1/ fsrf09.inp 2/fsrf44.inp 2/ &
     flip / buffer 3.0 / dpinch 1.0 / dmin 3.0
```

Three surfaces are read and buffer layers are added at 3 meters below and 3 meters above the unit interface fsrf09.inp. The units are
 pinched where they are not more than 1 meter thick, and the minimum distance to the next layer is 3 meters.

 
```
cmo create cmo_stack

stack/layers/avs/ &
  surf-12.inp 1   &
  surf-5.inp  2 3 &
  surf5.inp   3   &
  surf2_slope.inp 4 &
  surf25.inp  4 1 / trunc 4 / pinch 0.

stack/fill/mohex/cmo_stack

hextotet//motet/mohex
```
This command reads a list of quad surfaces and assigns material values 1 through 4. The first thickness (between surf-12.inp and surf-5.inp) is
refined by 3, so that 3 layers are added between these file surfaces. All materials will be 1 in this refined unit. 
The next two units, material 2 and 3, will have no refinement layers added. The last unit is
 refined once, with a layer between the file surfaces surf2_slope.inp and surf25.inp.
<br>
 The fill option will fill the space between quad surfaces with hex elements. This hex grid will have 4 units and 10 layers.
<br>
 The hextotet command can be used to convert the hex grid to a tet grid. Note that the second option to hextotet is defaulted. This
 allows hextotet to check on the grid's mesh type and use the appropriate tet conversion. There will be 6 tet from each hex and
 there are 3 tets from each prism.


### LINKS

 [test/suite/test_stack](https://github.com/lanl/LaGriT/tree/master/test/suite/test_stack) has input files for all options.

 [Simple Examples for stack](../stack_demo.md)

 [Advanced Examples for stack](../stack_demo2.md)

