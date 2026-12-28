---
title: "LaGriT Commands - Alphabetical"
tags: command list all options
header_image: commands.jpg
header_title: LaGriT Commands
header_subtitle: Alphabetic listing of every command, with links to each command's page.
---

<a name="top"></a>


|  | | |  | | | |  | | | |  | | | |  | | | |  | | | | | | |
| :----:  | :----:  | :----:  | :----: | :----:  | :----:  | :----:  | :----: | :----:  | :----:  | :----:  | :----: | :----:  | :----:  | :----:  | :----: | :----:  | :----:  | :----:  | :----: |  :----:  | :----:  | :----: |  :----:  | :----:  | :----: |
| [&nbsp;A&nbsp;](#a) | [&nbsp;B&nbsp;](#b) | [&nbsp;C&nbsp;](#c) | [&nbsp;D&nbsp;](#d) | [&nbsp;E&nbsp;](#e) | [&nbsp;F&nbsp;](#f) | [&nbsp;G&nbsp;](#g) | [&nbsp;H&nbsp;](#h) | [&nbsp;I&nbsp;](#i) | [&nbsp;J&nbsp;](#j) | [&nbsp;K&nbsp;](#k) | [&nbsp;L&nbsp;](#l) | [&nbsp;M&nbsp;](#m) | [&nbsp;N&nbsp;](#n) | [&nbsp;O&nbsp;](#o) | [&nbsp;P&nbsp;](#p) | [&nbsp;Q&nbsp;](#q) | [&nbsp;R&nbsp;](#r) | [&nbsp;S&nbsp;](#s) | [&nbsp;T&nbsp;](#t) | [&nbsp;U&nbsp;](#u) | [&nbsp;V&nbsp;](#v) | [&nbsp;W&nbsp;](#w) | [&nbsp;X&nbsp;](#x) | [&nbsp;Y&nbsp;](#y) | [&nbsp;Z&nbsp;](#z) |
{: .lg-letters}



--------------


<br>
<a name="a"></a><br>
* [**`ADDMESH`**](docs/commands/ADDMESH.md) (join meshes, merge multiple meshes) 
* [**`ASSIGN`**](docs/commands/ASSIGN.md) (set global mesh object variables)
<br>
<a name="b"></a><br>
* [**`BOUNDARY`**](docs/commands/BOUNDAR1.md) (set boundary attributes on surfaces)
* [**`BOUNDARY_COMPONENTS`**](docs/commands/BOUNDARY_C.md) (count boundary components)
* [**`BUBBLE`**](docs/commands/bubble.md) (extrude to 3D and extract boundary)
<br>
<a name="c"></a><br>
* [**`CALC_RDIST`**](docs/commands/calc_rdist.md) (calculate radial distance)
* [**`CMO`**](docs/commands/CMO2.md) (mesh object operations)
* [**`COLORMAP`**](docs/commands/COLORMAP.md) (build adjacency map)
* [**`COMPUTE`**](docs/commands/COMPUTE.md) (compute a new mesh attribute value)
* [**`CONDITION`**](docs/commands/CONDITION.md) (make a model fit to mesh: nothing thinner than t_min)
* [**`CONNECT`**](docs/commands/CONNECT1.md) (connect points into tetrahedral mesh)
* [**`COORDSYS`**](docs/commands/COORDSY.md) (change coordinate system)
* [**`COPYPTS`**](docs/commands/COPYPTS.md) (copy points into mesh object)
* [**`CREATEPTS`**](docs/commands/createpts.md) (create point distribution)
* [**`CREATEPTS/CONFORMING_VORONOI`**](docs/commands/createpts/createpts_conforming_voronoi.md) (vertices whose Voronoi cells follow the surfaces of a model)
* [**`CREATE_GRAPH`**](docs/commands/create_graph.md) (create adjacency graph)
* [**`CRUSH_THIN_TETS`**](docs/commands/crush_thin_tets.md) (reduce number of thin tets)
<br>
<a name="d"></a><br>
* [**`DEFINE`**](docs/commands/DEFINE.md) (assign value to variable name)
* [**`DEREFINE`**](docs/commands/DEREFINE.md) (merge nodes away)
* [**`DOPING`**](docs/commands/DOPING1.md) (deprecated, see interpolate)
* [**`DUMP`**](docs/commands/DUMP2.md) (write output files)
* [**`DUMP_RECOLOR`**](docs/commands/DUMP_RECOLOR.md) (use adjacency map)
<br>
<a name="e"></a><br>
* [**`EDIT`**](docs/commands/EDIT2.md) (print some mesh info)
* [**`ELMTEST`**](docs/commands/elmtest.md) (validate connectivity)
* [**`ELTSET`**](docs/commands/ELTSET2.md) (set of elements for mesh object)
* [**`EXTRACT`**](docs/commands/EXTRACT1.md) (extract 2D from 3D)
* [**`EXTRACT SURFMESH`**](docs/commands/dump/EXTRACT_SURFMESH.md) (extract boundary surface)
* [**`EXTRUDE`**](docs/commands/extrude.md) (extrude a surface)
<br>
<a name="f"></a><br>
* [**`FIELD`**](docs/commands/FIELD.md) (manipulate a field attribute)
* [**`FILTER`**](docs/commands/FILTER.md) (filter duplicate nodes)
* [**`FINISH`**](docs/commands/FINISH.md) (end processing, EXIT)
* [**`FSET`**](docs/commands/FSET.md) (set of faces for mesh object)
<br>
<a name="g"></a><br>
* [**`GENIEE`**](docs/commands/GENIEE.md) (make or check element connectivity)
* [**`GEOMETRY`**](docs/commands/geometry.md) (name geometry for mesh object)
* [**`GRID2GRID`**](docs/commands/GRID2GRID.md) (convert elements)
<br>
<a name="h"></a><br>
* [**`HELP`**](docs/commands/HELP.md) (print global variable)
* [**`HFIELD`**](docs/commands/HFIELD.md) (a spacing h from sources, for poisson_disk)
* [**`HEXTOTET`**](docs/commands/HEXTOTE.md) (convert elements, see grid2grid)
<br>
<a name="i"></a><br>
* [**`IMPROVE_TETS`**](docs/commands/IMPROVE_TETS.md) (improve the worst tet quality, vertex set kept)
* [**`INFILE`**](docs/commands/INPUT.md) (read commands from a file, also input)
* [**`INPUT`**](docs/commands/INPUT.md) (read commands from a file, also infile)
* [**`INTERSECT`**](docs/commands/INTERSECT.md) (intersect 2D meshes to get line)
* [**`INTERSECT_ELEMENTS`**](docs/commands/intersectelements.md) (intersect meshes)
* [**`INTERPOLATE`**](docs/commands/main_interpolate.md)(values from nodes or elements)
<br>
<a name="k"></a><br>
* [**`KDTREE`**](docs/commands/kdtree.md) (represent mesh as kd-tree)
<br>
<a name="l"></a><br>
* [**`LOG`**](docs/commands/LOG.md) (turn log file off and on)
* [**`LOOP`**](docs/commands/loop.md) (execute command multiple times)
* [**`LOWER_D`**](docs/commands/lower_d.md) (create lower dimension structures)
<br>
<a name="m"></a><br>
* [**`MASSAGE`**](docs/commands/MASSAGE.md)(optimize the grid)
* [**`MASSAGE2`**](docs/commands/MASSAGE2.md) (optimize based on gradient field)
* [**`MATH`**](docs/commands/MATH.md) (math operations on attributes)
* [**`MEMORY`**](docs/commands/memory.md) (query state of memory)
* [**`MERGE`**](docs/commands/MERGE.md) (remove nodes)
* [**`METIS`**](docs/commands/metis.md) (graph partition algorithms)
* [**`MODE`**](docs/commands/MODE.md) (set modes)
* [**`MREGION`**](docs/commands/MREGION.md) (define material region for mesh object)
<br>
<a name="n"></a><br>
* [**`NEGATIVE_AIJ`**](docs/commands/NEGATIVE.md) (test bndry for neg. coef.)
<br>
<a name="o"></a><br>
* [**`OFFSETSURF`**](docs/commands/OFFSETSURF.md) (offset a triangulated surface)
<br>
<a name="p"></a><br>
* [**`PERTURB`**](docs/commands/PERTURB.md) (perturb node locations)
* [**`PSET`**](docs/commands/PSET.md) (set of nodes for mesh object)
* [**`PSTATUS`**](docs/commands/PSTATUS.md) (operate on point set)
<br>
<a name="q"></a><br>
* [**`QUADXY`**](docs/commands/QUADXY.md) (define a logical X,Y node set)
* [**`QUADXYZ`**](docs/commands/QUADXYZ1.md) (define a logical X,Y,Z node set)
* [**`QUALITY`**](docs/commands/QUALITY.md) (report mesh quality values)
<br>
<a name="r"></a><br>
* [**`RADAPT`**](docs/commands/RADAPT.md) (adaptive smoothing)
* [**`RANKVOLUME`**](docs/commands/rankvolume.md)(list small volume elements)
* [**`READ`**](docs/commands/READ.md) (read input file)
* [**`RECON`**](docs/commands/RECON.md) (swap edges/faces)
* [**`REFINE`**](docs/commands/REFINE.md) (refine elements, edges)
* [**`REFINE2D`**](docs/commands/refine2d.md) (refine a triangle)
* [**`REGION`**](docs/commands/REGION.md) (define a geometric region)
* [**`REGNPTS`**](docs/commands/REGNPTS.md) (distributes nodes in region)
* [**`REORDER`**](docs/commands/REORDER.md) (reorder nodes in a mesh)
* [**`RESETPTS`**](docs/commands/RESETPT.md) (reset node type values)
* [**`RM`**](docs/commands/RM.md) (remove nodes in area)
* [**`RMMAT`**](docs/commands/RMMAT.md) (remove a material)
* [**`RMPOINT`**](docs/commands/RMPOINT.md) (remove nodes or elements)
* [**`RMREGION`**](docs/commands/RMREGION.md) (remove a geometric region)
* [**`RMSPHERE`**](docs/commands/RMSPHERE.md) (remove nodes in a sphere)
* [**`RMSURF`**](docs/commands/RMSURF.md) (remove nodes in or on a surface)
* [**`ROTATELN`**](docs/commands/ROTATELN.md) (rotate nodes about a line)
* [**`ROTATEPT`**](docs/commands/ROTATEPT.md)  (rotate nodes about a point)
* [**`RZ`**](docs/commands/RZ.md) (deprecated, see createpts)
* [**`RZAMR`**](docs/commands/RZAMR.md) (deprecrated, see createpts)
* [**`RZBRICK`**](docs/commands/RZBRICK.md) (create a brick, hex mesh)
* [**`RZRAN`**](docs/commands/RZRAN.md) (deprecrated, see createpts)
* [**`RZS`**](docs/commands/RZS.md) (deprecrated, see createpts)
* [**`RZV`**](docs/commands/RZV_LG.md) (deprecrated, see createpts)
<br>
<a name="s"></a><br>
* [**`SCALE`**](docs/commands/SCALE.md) (scale node coordinates)
* [**`SETPTS`**](docs/commands/SETPTS.md) (set node type and material)
* [**`SETSIZE`**](docs/commands/SETSIZE.md) (set epsilon values based on space size)
* [**`SETTETS`**](docs/commands/SETTETS.md) (make parent-child nodes, set element material)
* [**`SMOOTH`**](docs/commands/SMOOTH.md) (optimize with node smoothing)
* [**`SORT`**](docs/commands/SORT.md) (sort an attribute)
* [**`STACK`**](docs/commands/STACK.md) (read and merge surfaces)
* [**`SURFACE`**](docs/commands/SURFACE.md) (define a geometric surface)
* [**`SURFPTS`**](docs/commands/SURFPTS.md) (make nodes on a surface)
<br>
<a name="t"></a><br>
* [**`TRANS`**](docs/commands/TRANS.md) (translate node coordinates)
* [**`TRIANGULATE`**](docs/commands/TRIAGN.md) (triangulate inside polygon)
<br>
<a name="u"></a><br>
* [**`UNG2AVS`**](docs/commands/UNG2AVS.md) (UNGenerate to AVS)
* [**`UPSCALE`**](docs/commands/UPSCALE.md) (attributes from a fine grid to a coarse grid)
<br>
<br> <a name="z"></a>
* [**`ZQ`**](docs/commands/ZQ.md) (deprecrated, see cmo/setatt)
<br>
<br>
[Back to Top](#top)
<br>
<br>
[Tutorials and Examples](tutorial/index.md)
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br>
<br> 
<br>
<br>
<br>
<br>
<br>
<br>
<br>
