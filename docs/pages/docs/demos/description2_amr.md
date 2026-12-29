---
title: "Demo: addmesh / amr"
tags: addmesh amr
---

# Demo: addmesh / amr

[**`addmesh / amr`**](../commands/ADDMESH.md#amr) adds a mesh as a refinement of another one. Here a mesh of hexes gets two levels of refinement: cells of size 1/2 are put into the middle of a cube of cells of size 1, and cells of size 1/4 into the middle of those.

<a href="output/addmesh_amr.svg"><img width="980" src="output/addmesh_amr.svg" alt="Three meshes of hexes, one refined cell and its children, and the result cut open"></a>

LaGriT input file: [lagrit_input_amr.txt](input/lagrit_input_amr.txt)

## Step 1. Three meshes

Each cell of mo_2 must be in one cell of mo_1, and each cell of mo_3 in one cell of mo_2.

```
cmo / create / mo_1 / / / hex
createpts / brick / xyz / 9 9 9 / 0. 0. 0. / 8. 8. 8. / 1 1 1
cmo / create / mo_2 / / / hex
createpts / brick / xyz / 9 9 9 / 2. 2. 2. / 6. 6. 6. / 1 1 1
cmo / create / mo_3 / / / hex
createpts / brick / xyz / 9 9 9 / 3. 3. 3. / 5. 5. 5. / 1 1 1
```

## Step 2. Two levels of refinement

```
addmesh / amr / mo_12 / mo_1 / mo_2
addmesh / amr / mo_amr / mo_12 / mo_3
```

mo_amr has all 1536 cells of the three meshes. Three attributes of the cells tell how they belong together:

| attribute | value |
| :--- | :--- |
| `itetpar` | the parent: the cell that was refined, 0 for none |
| `itetkid` | the first child, 0 if the cell is not refined |
| `itetlev` | the level: 0 for the cells of mo_1, 1 for those of mo_2, 2 for those of mo_3 |

## Step 3. The cells that are not refined

The refined cells are still in the mesh, in the same place as their children. Without them the cells fill the cube once: 1408 cells with the volume 512.

```
cmo / copy / mo_leaves / mo_amr
cmo / select / mo_leaves
eltset / e_refined / itetkid / gt / 0
rmpoint / element / eltset, get, e_refined
rmpoint / compress
```

[Back to the demos of addmesh](main_addmesh.md)
