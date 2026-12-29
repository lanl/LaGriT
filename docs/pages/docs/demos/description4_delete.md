---
title: "Demo: addmesh / delete"
tags: addmesh delete
---

# Demo: addmesh / delete

[**`addmesh / delete`**](../commands/ADDMESH.md#delete) removes the cells of a mesh that overlap another mesh. Here a long box of hexes cuts a tunnel through a cube of tets.

<a href="output/addmesh_delete.svg"><img width="980" src="output/addmesh_delete.svg" alt="Result of addmesh / delete"></a>

LaGriT input file: [lagrit_input_delete.txt](input/lagrit_input_delete.txt)

```
addmesh / delete / mo_del / mo_1 / mo_2
rmpoint / compress
resetpts / itp
```

mo_1 has 4544 tets; 894 of them overlap mo_2 and are removed. **addmesh / delete** marks the vertices that no tet uses any more, and **rmpoint / compress** removes them. mo_1 and mo_2 do not change.

[Back to the demos of addmesh](main_addmesh.md)
