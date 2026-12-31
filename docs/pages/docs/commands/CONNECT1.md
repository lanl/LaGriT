---
title: CONNECT
tags: connect, tet, Delaunay
--- 

# CONNECT #

-----------------------


Connect the nodes into a Delaunay tetrahedral or triangle grid. The Delaunay criterion requires that the circumsphere (circumcircle) defined by each tetrahedron (triangle) contains no mesh nodes in its interior. If the target simulator is one that uses two-point flux approximation and Voronoi control volumes (FEHM, PFLOTRAN, TOUGH2), use **connect** to create the mesh, then **dump/stor** to compute and output geometric coefficients file.

[Click here for a description of Delaunay](https://en.wikipedia.org/wiki/Delaunay_triangulation)
  
[Click here for more details on the connect algorithm](https://lanl.github.io/LaGriT/pages/docs/connect_notes.html)

  
## SYNTAX ##

<pre>
<b>connect</b> / [ <b>delaunay</b> ] / [ ifirst,ilast,istride ] / [ <b>noadd</b> ] [ <b>check_interface</b> ] [ <b>old_order</b> ] [ <b>exact</b> [ / <b>desliver</b> [, tol ] ] ] [ <b>nohull</b> ]
</pre>

The keywords **noadd**, **check_interface**, **old_order**, **exact**, **desliver** and **nohull** may be given in any position after **connect**, in any combination.


## OPTIONS
 
 **`delaunay`** is the algorithm (the only one; it may be left out). It starts from an enclosing triangle or tetrahedron that contains all nodes and inserts the nodes one at a time. For mesh points with several materials (imt values separated by material interfaces from **surface** / **region** / **mregion**), connect then looks for edges that cross an interface and adds points where they cross, to make a conforming mesh; mesh quality may suffer. It also adds a point in the middle of each triangle or tetrahedron of very small area or volume.
  
*`ifirst,ilast,istride`* (or **pset,get,** *name*) connects only those nodes. It may follow **connect** directly: `connect/1,0,0` is `connect/delaunay/1,0,0`.

**`noadd`** (2D and 3D) adds no points: neither at material interfaces nor in small triangles or tetrahedra. The mesh connects exactly the given nodes; edges may cross material interfaces.

**`check_interface`** (3D) does a more exhaustive job of making sure there are no edges of the mesh that cross a material boundary: it also checks edges between two nodes tagged itp='intrface'. In 2D it gives a warning and is ignored.

*`big_tet_coordinates`* (deprecated) The 12 coordinates of the enclosing tetrahedron (3D) or 9 of the enclosing triangle (2D), after the point range. They are used with a WARNING that the option will be removed; connect places the enclosing tetrahedron or triangle itself. Fewer numbers give a WARNING and are ignored. (LaGriT V3.3.3 and earlier read 12 numbers after the point range whatever was there, so `connect/delaunay/1,0,0/noadd` made no tetrahedra.)

**`exact`** (3D) decides every in-sphere and orientation test exactly instead of with a tolerance (src/lg_predicates3d.c: double precision with Shewchuk's error bounds; where that cannot decide, double-double arithmetic or exact integer arithmetic), and adds no points in small tetrahedra. The result is the Delaunay tetrahedralization of the points: no vertex is dudded for being close to a circumsphere, and no points are added. Use it for points that are nearly but not exactly on common spheres, such as a jittered grid: on a 12 x 12 x 12 grid jittered by 1e-9, plain connect leaves about 4,000 faces not Delaunay, adds 281 points and leaves 4 points out; **connect / exact** adds and loses none and is exactly Delaunay. Its cost over plain connect is about 10% for ordinary point sets (random, graded, clustered, Poisson-like), about 35% for a lattice whose spacing is a short binary number (1, 0.5, 10, 25, at any offset), and about 50% in time for a lattice with a spacing such as 1/63 or 0.1, whose many exact ties must each be proved exactly zero. For an exact lattice plain connect is already Delaunay (only ties); **exact** matters when the points are near, but not exactly on, common spheres. The Delaunay tetrahedralization of such points has thin tets; for points that are meant to be coplanar and cospherical but are off by round-off (the **createpts / rtp** sphere, for example), some of them are flat to round-off (zero or negative volume in floating point), so use plain connect there. In 2D the tests are always exact for points in a coordinate plane, and **exact** has no effect.

**`desliver`** [, *tol* ] (3D, with **exact**; on by default) *(new after V3.4.0)*. The exact Delaunay tetrahedralization of points with near ties (four or more points within round-off of one circle or sphere, as the seeds of a conforming Voronoi mesh and jittered lattices have) holds slivers: tets whose volume is about 1e-17 of their size, made of four points of one near-tie group. They are correct for the rounded coordinates, but give Voronoi faces of zero area and trouble anything that divides by a tet's volume. After connecting, **connect / exact** removes them with 3-2 and 4-4 flips (LaGriT's find3to2 / flip3to2 and find4to4 / flip4to4), making a flip only when every new tet is positive in the exact orientation test and every face it touches stays Delaunay within *tol* (delta/L &ge; -*tol*, delta the distance between the two circumcenters along the face normal and L the face's mean edge, as cv_dual measures it). The mesh is then Delaunay within *tol* rather than exactly, the control volumes and coupling coefficients are unchanged to about *tol*, and the total volume is exactly the same. Default *tol* 1e-10; **desliver, 0** turns the pass off and gives the exact Delaunay tetrahedralization. connect reports `connect: desliver (tol 1.0E-10): N slivers` and how many were removed by each kind of flip and how many are left (a sliver with no flip that passes the tests). On 50,644 conforming Voronoi seeds of a crest at 45 degrees: 2,536 slivers, 2,110 removed by 3-2 flips and 255 by 4-4 flips, 171 left. On the **createpts / rtp** sphere the tets flat to round-off go from 159 to 16. With plain **connect**, **desliver** gives a message and does nothing. Tests: test/suite/test_connect_desliver, test_connect_exact.

**`nohull`** (3D) leaves out the last step of 3D connect, which adds the Delaunay tets between the mesh and the convex hull of the points *(new in V3.4.0)*. Thin tets along the hull are lost with the enclosing tetrahedron (1.3% of the hull's volume for random points, 7.7% for a 100 x 1 x 1 box); connect now puts them back, so the mesh covers the convex hull (pockets flatter than 1e-6 of their size, round-off in points meant to lie in a plane, are left open). The tets added are Delaunay, and many are thin, as Delaunay tets along a hull are. **nohull** gives the mesh of LaGriT V3.3.3 and earlier.

**`old_order`** (2D and 3D; may be added anywhere in the command) inserts the points in the order used by LaGriT V3.3.3 and earlier, a fixed prime stride through the point list. By default connect inserts more than 100 points in a Biased Randomized Insertion Order (BRIO; Amenta, Choi and Rote, 2003): the points are split at random into rounds that double in size, each round is sorted along a Morton (Z-order) curve (in 2D on the two coordinates of the points' plane, in 3D on all three), and the rounds are inserted smallest first. Each insertion then starts close to the new point, so connect time grows about linearly with the number of points, whatever order they are given in (256,000 random points: 2D about 23 times faster, 3D about 5 times faster than V3.3.3). The random choices use a fixed seed, so a run is reproducible. The mesh is the same in either order except where points are exactly cocircular or cospherical (a regular grid, say: in 3D a cube splits into 5 or 6 tets), where either choice is Delaunay; **old_order** reproduces the choices of older versions.




## USAGE


For 2D and connecting points on a planar surface, the mesh must have **ndimensions_topo**=2 and **ndimensions_geom**=2. This command will create a mesh object with settings appropriate for the connect command.
*Note: the command will fail if you forget the spaced slashes acting a place holders for other options.*
```
cmo/create/ cmotri / / / triplane
```

**connect** writes the tetrahedra or triangles in the current mesh object, so this must be a mesh object for them: **tet** (the default of **cmo / create**) for 3D, **triplane** for 2D. A mesh object that already has tetrahedra or triangles may be connected again: they are replaced. In a mesh object for other cells (**hex**, **pri**, **pyr**, **hyb**, **quad**), with or without cells in it, **connect** gives an ERROR and changes nothing *(new after V3.4.0; before, it wrote a wrong mesh there)*. To connect the vertices of such a mesh, copy them to a mesh object for tetrahedra first:
```
cmo / create / mo_tet / / / tet
copypts / mo_tet / mo_hex
cmo / select / mo_tet
connect
resetpts / itp
```



The connect command does not filter out coincident vertices (sqrt[(xi-xj)<sup>2</sup> + (yi-yj)<sup>2</sup> + (zi-zj)<sup>2</sup>] < epsilon). Use the following commands before connect to remove duplicate points.
```
filter/ 1,0,0
rmpoint/compress
```


In 2D the points may lie in any plane. When they lie in a coordinate plane (every z the same, or every y, or every x), the triangulation is exactly Delaunay and covers the convex hull of the points: the in-circle and orientation tests are exact (they do not depend on tolerances or on how far the points are from the origin), and the triangles along the hull that the construction leaves out are added at the end. A hull corner flatter than 1e-6 (the triangle's height less than 1e-6 of its base) is not filled: that is round-off in points meant to lie on a straight side, and the sliver would only harm the mesh. Points in a tilted plane are connected as in LaGriT V3.3.3 and earlier, followed by **recon/0**.

In 3D, for better precision where large coordinate numbers are being used, move the points close to zero before using connect, and back afterwards. **trans / zero** and **trans / original** do this without having to know the coordinates:
```
trans / 1,0,0 / zero
connect
trans / 1,0,0 / original
```
In 2D, for points in a coordinate plane, the tests are exact and this is not needed.

The connect algorithm creates a triangulation or tetrahedralization of the convex hull. If the domain to be meshed is not convex, there is no guarantee that all of its faces and edges will be within the specified mesh boundary. Connections will be formed across non-convex boundaries. 


In 3D (and in 2D in a tilted plane) a convex geometry is not guaranteed. A point distribution over a large region where spacing varies from very small to very large can result in high aspect ratios with small concavities formed on mesh boundaries. You can mitigate the impact by adjusting the mesh resolution. Generally high aspect ratio tets (long dimension along the external boundary) are more of a problem. This means that mesh refinement that brings the mesh closer to unit aspect ratio will help.

  
The connect command may refuse to add nodes that will result in near
  zero-volume tetahedra. The volume tests are based on the mesh object
  epsilons. To ensure that these epsilons are based on the geometry,
  issue a **setsize** command before **setpts**. Expert users may adjust the epsilons with the **cmo/setatt** command. 


While a large mesh is made, connect writes how far it is: a line at each 5%, but 3 seconds or more apart, so at most 20 lines, and none for a small mesh *(new after V3.4.0)*:
```
 connect:  50% done    1500000 vertices   10123913 tets
 connect:  65% done    1950000 vertices   13162878 tets
 connect:  80% done    2400000 vertices   16205233 tets, 1 for later
```
The percentage counts the vertices. *for later* are vertices that could not be connected yet; they are tried again when the others are done, some of them many times (lines `tried again`, with twice as long between two lines each time). When connect adds vertices between materials (it says so), it counts these from 0% again.

The connect command will report if it is successful, check to see if there are any problems. For instance, connect may finish but may not be able to include all points due to a non-convex boundary or a poor point distribution. For instance:
```
 Dudding      7181 points that have no associated tetrahedra.

 The mesh is complete but could not include all points.                         
 Number of points that could not be connected:       7181                       
 
  mo_tet: ... tets; 7181 of ... vertices are NOT connected
LaGriT FINISH: connect
```

The first ten of these points are listed; [**`mode/verbose/on`**](MODE.md) lists them all, and what the last steps did (hull, flips, slivers). If all is well, the end of the report is, for example *(new after V3.4.0)*:

```
 The mesh is now complete!

  mo_vor: 1056233 tets, all 150925 vertices connected
  6842 flat tets are left; they do not change the Voronoi cells (normal)
LaGriT FINISH: connect, 5.2 s
```

## EXAMPLES ##

```
connect
```

```
connect/delaunay/
```
These two commands are the same, they create the Delaunay tetrahedral connectivity of all nodes in the mesh. Add nodes to break multi-material connections.

```
cmo / create / mo_tri / / / triplane
createpts / xyz / 4 4 1 / 0. 0. 0. / 1. 1. 0. / 1 1 1
cmo / setatt / mo_tri / imt / 1 0 0 / 1
connect
cmo / setatt / mo_tri / itetclr / 1 0 0 / 1
resetpts / itp
```
Create a triplane mesh object (ndimensions_topo=2 and ndimensions_geom=2) with 4 x 4 points on plane with Z = 0. Connect into triangles and set node and element materials to 1. The resetpts/itp command will define the boundary nodes for this mesh.

```
connect/delaunay/1,0,0/noadd
connect/noadd/check_interface
connect/old_order/noadd
```

Keywords in any order: connect all nodes without adding points; the same with the extra interface check (3D); without adding points, in the insertion order of LaGriT V3.3.3 and earlier.

```
connect /pset, get, mypoints
```

Create the Delaunay tetrahedral connectivity of a subset of nodes with the name mypoints.

```
connect/noadd
```

Create the Delaunay tetrahedral connectivity of  all nodes in the  mesh and disregard material interfaces.
  
```
# create a 2D triangle mesh
cmo / create / mo_tri / / / triplane

# Make some points at the four corners
createpts / xyz / 5 5 1 / 0. 0. 0. / 1. 1. 0. / 1 1 1

# Add some random points and delete duplicate points
createpts / random / xyz / 0.4 / 0.1 0.1 0. / 0.9 0.9 0.
filter / 1 0 0
rmpoint / compress

# set some defaults for the connect routine
cmo / setatt / mo_tri / imt / 1 0 0 / 1
cmo / setatt / mo_tri / itp / 1 0 0 / 0

connect

# set default materials and boundary tags
cmo / setatt / mo_tri / itetclr / 1 0 0 / 1
resetpts / itp
```

Create a simple 2D triangle mesh. Set defaults for material and boundary tags for nice behavior. This starts with points at the corner of a box and fills with random points. The connect command will create the triangulation and the result is a single material mesh with inside/outside boundary points tagged with the itp attribute.

```
connect/check_interface
```

Create the Delaunay tetrahedral connectivity of  all nodes in the
  mesh with added checking of edges that have both nodes tagged as
  itp='intrface' to be sure that the edge does not cross a material
  interface. This option is more expensive but may fix situations
  where multi-material edges do not get refined because they connect
  an 'intrface' node to an 'intrface' node. 
  

 [Click here for 2D demos](../demos/main_2d_connect.md)

 [Click here for 3D demos](../demos/main_connect.md)

The **connect** command replaces the LaGriT V1 command **search/delaunay**.

