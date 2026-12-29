---
title: RMPOINT
tags: rmpoint
---

# RMPOINT

---------------------


Tag or remove nodes and elements from a mesh.   


Dudded nodes, or nodes marked for removal have  their  itp array marked with **ifitpdud** (21).
Dudded elements have a negative value for the first entry in the **itet** vertex list.  

The tagged mesh object nodes and elements are treated as invisible until they are removed from the mesh object. 


## SYNTAX

<pre>
<b>rmpoint</b>/ifirst,ilast,istride/[<b>exclusive</b> or <b>inclusive</b> ]

<b>rmpoint</b>/<b>compress</b>/

<b>rmpoint/zero_volume</b>/threshold

<b>rmpoint/element</b> [tet_list or <b>eltset,get</b>,esetname]

<b>rmpoint/womesh</b> 

<b>rmpoint/sparse</b> / ifirst,ilast,istride / [sparsity] / [outside_distance] / [interface_distance]

</pre>


`/ifirst,ilast,istride` / [**exclusive** or **inclusive** ] removes the elements at once and marks nodes for removal; **`compress`** then removes the marked nodes.
If  **exclusive** (default), an element is removed only if all of its nodes are in the selection. If  **inclusive**, any element with a node from the selected set is removed. A selected node is marked (dudded) when no element that is left uses it.



**`compress`** remove all marked nodes and update the arrays. The nodes and elements that are left stay in the same order, and get new numbers without gaps. Psets and eltsets keep their members. (To order the nodes by material, use [**`sort`**](SORT.md) and [**`reorder`**](REORDER.md).)

 

**`zero_volume`** will remove elements whose volumes are less than or equal to the specified `threshold`. 


**`element`** will remove elements at once: those of a `tet_list` or of **eltset,get**,esetname, and without either all marked (negative **itet**) elements. Nodes that no element uses any more are marked for **`compress`**.


**`womesh`** will mark stray nodes that are not connected to any element and that are not parent nodes. 


**`sparse`** makes a mesh of tets coarser: it removes nodes of the selection that are inside the mesh, compresses the mesh and connects it again. It is for tets only; any other mesh is refused with an ERROR. Use it with caution; [**`massage`**](MASSAGE.md) is almost always better. `sparsity` (default 0) is the part of the nodes to keep, chosen at random: 0 removes them all, 1 none. `outside_distance` and `interface_distance` (default 1) are how many layers of nodes are kept next to the outside and next to interfaces between materials; the nodes on them always stay.

An unknown option is refused with an ERROR, and nothing is changed.






## EXAMPLES

```
rmpoint/ pset,get,pset1
rmpoint/compress
```
Remove the elements all of whose nodes are in pset1, and mark the nodes of pset1 that no other element uses.
Then remove the marked nodes and update the mesh object arrays. 


```
rmpoint/zero_volume/1.e-16
rmpoint/compress
```
Remove all elements with volumes less than 1.e-16

```
rmpoint/element/27 259 1009
rmpoint/compress
```
Remove the three specified elements

```
rmpoint/element/eltset,get,e_mat1
rmpoint/compress
```
Remove the elements in the element set named e_mat1
