---
title: ADDMESH
tags: addmesh merge amr append glue excavate reflect match pyramid delete intersect
--- 

# ADDMESH #

-------------------------------------

This command joins two meshes to one. **`merge`** and **`append`** are the ones used most: they collect many mesh objects in one, which can make refinement based on objects easier to manage. The others cut, refine, move or mirror a mesh first.

| [**`add`**](#add) | [**`amr`**](#amr) | [**`append`**](#append) | [**`delete`**](#delete) |
| [**`excavate`**](#excavate) | [**`glue`**](#merge) | [**`intersect`**](#intersect) | [**`match`**](#match) |
| [**`merge`**](#merge) | [**`pyramid`**](#pyramid) | [**`reflect`**](#reflect) | [names, sets, attributes](#rules) |

<a href="figures/addmesh_options.svg"><img width="990" src="figures/addmesh_options.svg" alt="The results of merge, delete, add, amr and pyramid"></a>

NOTE: Nothing is done to clean up the point types (itp) after **addmesh**, and vertices at the same place stay two vertices. Usually [**`filter`**](FILTER.md), [**`rmpoint / compress`**](RMPOINT.md) and [**`resetpts / itp`**](RESETPT.md) come next.


## SYNTAX 

<pre>
<b>addmesh / add</b> / mesh3 / mesh1 / mesh2 / [refine_factor] / [<b>tet</b> or <b>edge</b>]
<b>addmesh / amr</b> / mesh3 / mesh1 / mesh2
<b>addmesh / append</b> / mesh3 / mesh1 / mesh2
<b>addmesh / delete</b> / mesh3 / mesh1 / mesh2
<b>addmesh / excavate</b> / mesh3 / mesh1 / mesh2 / [<b>connect</b>]
<b>addmesh / glue</b> / mesh3 / mesh1 / mesh2
<b>addmesh / intersect</b> / pset_name / mesh1 / mesh2
<b>addmesh / match</b> / mesh3 / mesh1 / mesh2 / i1 i2 i3 / i4 i5 i6
<b>addmesh / match</b> / mesh3 / mesh1 / mesh2 / x1 y1 z1 / x2 y2 z2 / x3 y3 z3 / x4 y4 z4 / x5 y5 z5 / x6 y6 z6
<b>addmesh / merge</b> / mesh3 / mesh1 / mesh2
<b>addmesh / pyramid</b> / mesh3 / mesh1 / mesh2
<b>addmesh / reflect</b> / mesh3 / mesh1 / [<b>x</b> or <b>y</b> or <b>z</b>] / [origin] / [<b>bleed</b> or <b>nobleed</b>]
</pre>


## Names, sets and attributes <a name="rules"></a>

- **`mesh3` is made new.** If it exists, it is replaced. It can have the name of `mesh1`, of `mesh2`, or of both. It is the current mesh object afterwards.
- **`mesh1` and `mesh2` do not change** (unless `mesh3` has their name).
- **Vertices and cells:** those of `mesh1` come first, in their order, then those of `mesh2`. The numbers of the vertices of `mesh2` are in the mesh object attributes `ipointi` and `ipointj`: first and last. If `mesh1` has vertices but no cells and `mesh2` has cells, `mesh2` goes first, and a WARNING says so.
- **Psets and eltsets are not kept.** `mesh3` has none, also when it existed before and had some. Make them after **addmesh**, for instance from `imt` or `itetclr`. (Only a copy, see below, keeps the sets of its mesh.)
- **Attributes:** `mesh3` gets the attributes of the first mesh. The values of the second mesh are copied where it has an attribute of the same name and rank; attributes that only the second mesh has are not in `mesh3`. If `mesh3` exists and has its own name, it keeps its list of attributes instead.
- **A mesh that does not exist or is empty.** With **`merge`**, **`glue`** and **`append`** `mesh3` is a copy of the other mesh, and a WARNING is written (not when the missing one is `mesh3` itself). If `mesh3` already exists, the other mesh is added to it. So a loop can start with nothing: see the example. All other options stop with an ERROR.
- **After an ERROR** no mesh is made or changed.


## OPTIONS

### **`merge`**, **`glue`** <a name="merge"></a>

puts the vertices and cells of both meshes in one mesh object. Nothing else is changed: `imt` and `itetclr` stay as they are. **`glue`** is another word for **`merge`**. All types of cells can be combined.

### **`append`** <a name="append"></a>

the same as **`merge`**, but the materials of mesh2 get new numbers: one number is added to all `imt` and `itetclr` of mesh2, the largest `imt` or `itetclr` in mesh1, whichever is larger. So the meshes have no material number in common. To `icr` the largest `icr` of mesh1 is added.

### **`add`** <a name="add"></a>

puts a fine mesh, mesh2, into a coarse one, mesh1:

1. mesh1 is refined where the border of mesh2 crosses it, if all its cells are tets.
2. The cells of mesh1 that overlap mesh2 are removed.
3. mesh2 is added as with **`merge`**.

A gap stays between the two meshes. To close it, copy the vertices to a new mesh object of tets and use [**`connect`**](CONNECT1.md).

`refine_factor` is the number of times that mesh1 is refined. Without it, or when it is negative, mesh1 is refined until the largest tet on the border is not more than 5 times as large as the largest tet on the outside of mesh2, or until one more pass brings no progress. Every pass makes the tets at the border about 8 times smaller and gives about 4 to 5 times as many; more than 3 passes can take long.

**edge** (default) refines all edges of the tets on the border; **tet** puts a vertex in the middle of each of them.

**`add`** also writes the file `polygon.inp` (AVS) in the current folder: two surfaces, the faces of mesh1 around the hole (itetclr as in mesh1) and the outside of mesh2, for use in reconnecting the two meshes. A file of that name is overwritten without a warning.

### **`delete`** <a name="delete"></a>

mesh3 is mesh1 without the cells that overlap mesh2. mesh2 can be a surface: then the cells it cuts are removed.

A cell that only touches mesh2 is removed, too, if one of its vertices is on mesh2, or a vertex of mesh2 is on the cell.

The vertices that no cell uses any more are marked; [**`rmpoint / compress`**](RMPOINT.md) removes them.

### **`intersect`** <a name="intersect"></a>

makes the pset `pset_name` of mesh1: the vertices of mesh1 that are in a cell of mesh2, or on it. No mesh is made. mesh1 is the current mesh object afterwards.

### **`amr`** <a name="amr"></a>

adds mesh2 as a refinement of mesh1: the cell of mesh1 that contains the middle of a cell of mesh2 is its parent. The attributes `itetpar` (parent), `itetkid` (first child) and `itetlev` (level) are set as [**`refine / amr`**](REFINE.md) does. The parents stay in the mesh. A cell of mesh2 that is in no cell of mesh1 has the parent 0, and a message says so. Vertices at the same place are marked by [**`filter`**](FILTER.md); **`rmpoint / compress`** makes them one.

The demo [addmesh / amr](../demos/description2_amr.md) shows two levels of refinement.

### **`match`** <a name="match"></a>

the same as **`merge`**, but mesh2 is first moved, turned and scaled, so that three of its points come to three points of mesh1: 4 to 1, 5 to 2 and 6 to 3. The points are given as six numbers of vertices, the first three in mesh1 and the last three in mesh2, or as 18 coordinates.

<a href="figures/addmesh_match.svg"><img width="850" src="figures/addmesh_match.svg" alt="Three points of mesh2 come to three points of mesh1"></a>

mesh2 moves as a rigid body: it keeps its shape. It is scaled by the distance of points 1 and 2 divided by that of points 4 and 5. Points 4 and 5 always come to 1 and 2. Point 6 comes to 3 if the two triangles have the same shape; if not, it comes into the plane of 1, 2 and 3, and a WARNING gives the distance. The three points must not be on a line.

In LaGriT V3.4.0 and earlier, **`match`** distorted mesh2, except when it only had to be moved or turned about the z axis, and it changed mesh2 itself.

### **`pyramid`** <a name="pyramid"></a>

joins mesh1, of tets, and mesh2, of hexes. The common surface must have matching nodes: exactly two triangles of the tets on each quad of the hexes. A pyramid is made on each of these quads. It is cut out of the tets and gets their `itetclr`.

### **`excavate`** <a name="excavate"></a>

makes room in mesh1, a 2D or 3D mesh of any cells, for mesh2, a surface of triangles, such as a fault. The circumscribed sphere of each triangle is computed. All vertices of mesh1 inside a sphere are removed, with all cells that use them. mesh3 is what is left of mesh1. mesh2 is not in it, unless **connect** is given, which needs a 3D mesh1.

With a 2D mesh1 it makes room for lines: extrude the lines to a narrow strip of triangles that stands on them, use the strip as mesh2, then add the vertices of the lines with [**`copypts`**](COPYPTS.md) and [**`connect`**](CONNECT1.md). dfnWorks puts the lines of intersection into each fracture this way: [am14_excavate_2d.lgi](https://github.com/lanl/LaGriT/blob/master/test/suite/test_addmesh/am14_excavate_2d.lgi).

**connect** adds mesh2 as **`append`** does, and connects all vertices to tets with [**`connect`**](CONNECT1.md). Because the spheres are empty, the triangles of mesh2 are faces of the new tets, if the surface is a Delaunay triangulation and its parts are not too close to each other. The new `itetclr` come from **connect**, not from the cells of mesh1.

<a href="figures/addmesh_excavate.svg"><img width="980" src="figures/addmesh_excavate.svg" alt="A surface in a mesh of tets, the hole made for it, and the mesh after connect: crinkle cuts"></a>

In the figure mesh1 is a mesh of tets on [Poisson disk](createpts/createpts_poisson.md) points: [addmesh_excavate.lgi](figures/addmesh_excavate.lgi) with the surface [surf.inp](https://github.com/lanl/LaGriT/blob/master/test/suite/test_addmesh/surf.inp).

The word **bfs**, once another way to search, is accepted and changes nothing: the vertices are always found with a kd-tree.

### **`reflect`** <a name="reflect"></a>

mesh3 is mesh1, a mesh of tets, and its mirror image in the plane x, y or z = `origin`. The default is the plane x = 0. The largest `itetclr` of mesh1 is added to those of the image. With **bleed**, the default, the image gets the materials of mesh1 back where the two touch; with **nobleed** it keeps the new ones. Without a common face they stay different.

**`reflect`** also gives mesh3 a new geometry, `biggeom`: the box around it, with the surfaces `top`, `bottom`, `left`, `right`, `front` and `back` (z, x and y), the region `r1` and the mregion `m1`; and sets `icr1` at the vertices on them: 1 to 6 on the faces, 7 to 18 on the edges, 19 to 26 at the corners.


## EXAMPLES

```
addmesh/merge/ moall / moall / mo_fault1
addmesh/merge/ moall / moall / mo_fault2
addmesh/merge/ moall / moall / mo_fault3
cmo/printatt/ moall / itetclr / minmax
cmo/printatt/ moall / imt / minmax
```

mo_fault1, mo_fault2 and mo_fault3 are collected in the mesh object moall, which does not exist before the first line. The values of itetclr and imt are not changed: if they are 1, 2 and 3, moall has 1 to 3. With **append** in place of **merge**, and all values 1 in each of the three, the result is the same: 1, 2 and 3.

Once merged, a mesh can be intersected and refined based on moall instead of multiple calls using mo_fault1, mo_fault2 and mo_fault3. 

```
addmesh / add / mo_add / mo_coarse / mo_fine
cmo / create / mo_tet / / / tet
copypts / mo_tet / mo_add
cmo / setatt / mo_tet / imt / 1 0 0 / 1
cmo / setatt / mo_tet / itp / 1 0 0 / 0
connect
resetpts / itp
```

A fine mesh is put into a coarse one, and all vertices are connected to one mesh of tets.

```
addmesh / excavate / mo_new / mo_tet / mo_fault / connect
```

The surface mo_fault is put into the mesh of tets mo_tet.

[test/suite/test_addmesh](https://github.com/lanl/LaGriT/tree/master/test/suite/test_addmesh) has input files for all options.

[Click here for the demos of addmesh](../demos/main_addmesh.md)

