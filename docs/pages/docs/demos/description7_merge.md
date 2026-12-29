---
title: "Demo: addmesh / merge"
tags: addmesh merge
---

# Demo: addmesh / merge

[**`addmesh / merge`**](../commands/ADDMESH.md#merge) puts the vertices and cells of two meshes in one mesh object. Here three faults, surfaces of triangles, are collected.

<a href="output/addmesh_merge.svg"><img width="980" src="output/addmesh_merge.svg" alt="Result of addmesh / merge"></a>

LaGriT input file: [lagrit_input_merge.txt](input/lagrit_input_merge.txt)

```
addmesh / merge / mo_all / mo_all / mo_fault1
addmesh / merge / mo_all / mo_all / mo_fault2
addmesh / merge / mo_all / mo_all / mo_fault3
```

mo_all does not exist before the first line: it becomes a copy of mo_fault1, and the others are added to it. `imt` and `itetclr` stay as they are, so they tell which triangle belongs to which fault. If all faults had the same number, [**append**](description3_append.md) would give them different ones.

[Back to the demos of addmesh](main_addmesh.md)
