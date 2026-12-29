---
title: "Demo: addmesh / add"
tags: addmesh add
---

# Demo: addmesh / add

[**`addmesh / add`**](../commands/ADDMESH.md#add) puts a mesh of small tets into a mesh of large ones. The large tets are refined around the small ones, those that overlap them are removed, and the two meshes are put in one mesh object.

<a href="output/addmesh_add.svg"><img width="980" src="output/addmesh_add.svg" alt="Result of addmesh / add"></a>

LaGriT input file: [lagrit_input_add.txt](input/lagrit_input_add.txt)

## Step 1. Add

mo_1 fills the unit cube with tets on [Poisson disk](../commands/createpts/createpts_poisson.md) points at least 0.2 apart. mo_2 is a small cube in its middle, with points at least 0.05 apart.

```
addmesh / add / mo_add / mo_1 / mo_2
```

There is no `refine_factor`: mo_1 is refined until its tets around mo_2 are not more than 5 times as large as those of mo_2. A gap is left between the two meshes.

## Step 2. Close the gap

All vertices are copied to a new mesh object and connected to tets.

```
cmo / create / mo_con / / / tet
copypts / mo_con / mo_add
cmo / setatt / mo_con / imt / 1 0 0 / 1
cmo / setatt / mo_con / itp / 1 0 0 / 0
connect
resetpts / itp
```

The new tets are not only in the gap: where several vertices are on one sphere, **connect** can choose other tets than before.

[Back to the demos of addmesh](main_addmesh.md)
