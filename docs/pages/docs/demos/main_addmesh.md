---
title: "Demos: addmesh"
tags: addmesh
---

# Demos: addmesh

[**`addmesh`**](../commands/ADDMESH.md) joins two meshes to one. There is an example for each of these options:

| option | what it does | result |
| :--- | :--- | :--- |
| [**`add`**](description1_add.md) | a fine mesh is put into a coarse one | <img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_out2_tn.gif"> |
| [**`amr`**](description2_amr.md) | two levels of refinement | <img width="250" src="output/addmesh_amr.svg"> |
| [**`append`**](description3_append.md) | as merge, with new material numbers | <img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_append3_tn.gif"> |
| [**`delete`**](description4_delete.md) | the cells that overlap mesh2 are removed | <img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_delete_tn.gif"> |
| [**`intersect`**](description5_intersect.md) | a pset of the vertices inside mesh2 | <img width="250" src="https://lanl.github.io/LaGriT/assets/images/add_inter_tn.gif"> |
| [**`match`**](description6_match.md) | mesh2 is moved, turned and scaled first | <img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_mesh3_tn.gif"> |
| [**`merge`**](description7_merge.md) | the vertices and cells of both meshes | <img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_mesh3_tn.gif"> |

Repetitive grids made with **addmesh / glue**:

| input | image |
| :--- | :--- |
| [hlwg.lgc](hlwg.lgc) | [hlwg-pic.pdf](https://lanl.github.io/LaGriT/assets/images/hlwg-pic.pdf) |
| [hlres.lgc](hlres.lgc) | [hlres-pic.pdf](https://lanl.github.io/LaGriT/assets/images/hlres-pic.pdf) |
| [slad.lgc](slad.lgc) | [slad-pic.pdf](https://lanl.github.io/LaGriT/assets/images/slad-pic.pdf) |
