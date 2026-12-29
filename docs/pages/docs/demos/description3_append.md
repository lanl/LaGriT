---
title: "Demo: addmesh / append"
tags: addmesh append
---

# Demo: addmesh / append

[**`addmesh / append`**](../commands/ADDMESH.md#append) joins two meshes and gives the materials of the second one new numbers, so that no number is used twice.

<a href="output/addmesh_append.svg"><img width="980" src="output/addmesh_append.svg" alt="Result of addmesh / append"></a>

LaGriT input file: [lagrit_input_append.txt](input/lagrit_input_append.txt)

```
addmesh / append / mo_app / mo_1 / mo_2
```

mo_1 has the materials 1 and 2, mo_2 has 1, 2 and 3. The largest `imt` or `itetclr` of mo_1 is 2. It is added to all `imt` and `itetclr` of mo_2, which become 3, 4 and 5. With **merge** in place of **append** they would stay 1, 2 and 3.

[Back to the demos of addmesh](main_addmesh.md)
