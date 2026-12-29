---
GENERATOR: 'Mozilla/4.05C-SGI [en] (X11; I; IRIX64 6.5 IP30) [Netscape]'
Generator: 'Microsoft Word /98'
Template: 'Macintosh HD:Microsoft Office 98:Templates:Web Pages:Blank Web Page'
title: '
*arguments:'
---

 Example 2: addmesh / amr

  The objective is to join two meshes to create a third using the
  **addmesh / amr** command.
 
  Two cubes, one smaller than the other, each having a different grid
  resolution are combined. The **amr** option finds the intersection
  and refines one mesh to interface with the boundary of the other
  mesh using adaptive mesh refinement.

  Input

       [lagrit_input_amr](input/lagrit_input_amr.txt)

   

  Output Images
 

| mesh 1 | mesh 2 | combined (view 1) |
| :---: | :---: | :---: |
| [<img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_amr1_tn.gif">](https://lanl.github.io/LaGriT/assets/images/addmesh_amr1.gif) | [<img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_amr2_tn.gif">](https://lanl.github.io/LaGriT/assets/images/addmesh_amr2.gif) | [<img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_amr3_tn.gif">](https://lanl.github.io/LaGriT/assets/images/addmesh_amr3.gif) |

| combined (view 2) | combined (view 3) |
| :---: | :---: |
| [<img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_amr4_tn.gif">](https://lanl.github.io/LaGriT/assets/images/addmesh_amr4.gif) | [<img width="250" src="https://lanl.github.io/LaGriT/assets/images/addmesh_amr5_tn.gif">](https://lanl.github.io/LaGriT/assets/images/addmesh_amr5.gif) |
 
 
