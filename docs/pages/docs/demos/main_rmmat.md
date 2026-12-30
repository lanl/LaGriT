---
title: "EXAMPLE RMMAT"
tags: rmmat 
---

# RMMAT EXAMPLE


-----------------


 The objective is to use the [**`rmmat`**](../commands/RMMAT.md) command to modify a mesh by removing one of the material regions.

 The output consists of five gmv files, one showing the single material region, one showing a mesh with two materials included, and one each
 for the results of **rmmat/node**, **rmmat/element**, **rmmat/all**.



LaGriT Input Command File [lagrit_input_rmmat](input/lagrit_input_rmmat.txt)



<img width="980" src="output/demo_rmmat.svg" alt="A mesh with two materials, and the results of rmmat">

The red dots are the vertices of material 2 on the top.
