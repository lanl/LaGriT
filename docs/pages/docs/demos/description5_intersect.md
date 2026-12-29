---
title: "Demo: addmesh / intersect"
tags: addmesh intersect
---

# Demo: addmesh / intersect

[**`addmesh / intersect`**](../commands/ADDMESH.md#intersect) makes a pset of the vertices of one mesh that are in a cell of another mesh. Here a long box of hexes goes through a cube of tets.

<a href="output/addmesh_intersect.svg"><img width="980" src="output/addmesh_intersect.svg" alt="Result of addmesh / intersect"></a>

LaGriT input file: [lagrit_input_inter.txt](input/lagrit_input_inter.txt)

```
addmesh / intersect / p_in / mo_1 / mo_2
cmo / select / mo_1
cmo / setatt / mo_1 / imt / pset, get, p_in / 2
```

p_in is a pset of mo_1. No mesh is made. The last line gives these vertices the material 2.

[Back to the demos of addmesh](main_addmesh.md)
