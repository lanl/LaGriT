---
title: ROTATEPT
tags: rotatept
---

# ROTATEPT

---------

Rotates a mesh, or part of it, about a point.


## SYNTAX

<pre>
<b>rotatept</b>/ifirst,ilast,istride/[<b>no</b>]<b>copy</b> /xcen,ycen,zcen/theta/phi 
</pre>


`ifirst,ilast,istride` is the range of vertices, given by numbers or pset,get,pname.


**`nocopy`** keeps only the rotated vertices, the number of vertices does not change.


**`copy`** keeps the original vertices as well as the rotated ones.
The new vertices have the rotated coordinates but no other mesh attributes are set for them.


`xcen,ycen,zcen` is the center of rotation.


`theta`, in degrees, turns the mesh about the line through the center parallel to the y axis: +z turns toward +x, and +x toward -z.


`phi`, in degrees, turns the mesh about the line through the center parallel to the z axis: +x turns toward +y.


## HOW THE ROTATION IS APPLIED

First the whole mesh is turned by `theta` about y, then the result is turned by `phi` about z. Both lines go through the center and stay where they are; they do not turn with the mesh.

<a href="figures/rotatept_steps.svg"><img width="990" src="figures/rotatept_steps.svg" alt="The two steps: theta about the y axis, then phi about the z axis"></a>

With x, y, z measured from the center:

```
x1 =  x cos(theta) + z sin(theta)        x2 = x1 cos(phi) - y1 sin(phi)
y1 =  y                                  y2 = x1 sin(phi) + y1 cos(phi)
z1 = -x sin(theta) + z cos(theta)        z2 = z1
```

The mesh keeps its shape: distances, angles and volumes do not change. To undo a rotation, use `0/-phi` and then `-theta/0`. For a rotation about any other line use [**`rotateln`**](ROTATELN.md).


## WHAT CHANGED IN DECEMBER 2026

`theta` used to be added to the angle that each vertex has from the z axis. Every vertex moved away from the z axis in its own direction, not all in the same one, so the mesh changed its shape and cells could turn inside out.

<a href="figures/rotatept_change.svg"><img width="990" src="figures/rotatept_change.svg" alt="A block turned by theta 30, before and after the change"></a>

- With `theta` = 0 nothing changed.
- With `phi` = 0, vertices with y = `ycen` and x not less than `xcen` go to the same place as before.
- Everything else goes to another place than before. Input files with a `theta` other than 0 give another mesh now.


## EXAMPLES

```
define x1 38.
define x2 170.
define y1 17. 
define y2 81.
cmo/create/cmosink/ / /quad
quadxy/ 133 65 / x1 y1 0./ x2 y1 0./ x2 y2 0. / x1 y2 0.

rotatept/1,0,0/nocopy/ x2 y1  0./0. -16.5
```
rotate from right lower corner xmax and ymin

```
define XTRANS 55.
define YTRANS 30.
define ROT 30.

trans/1,0,0/0. 0. 0./ XTRANS YTRANS  0./                                
rotatept/1,0,0/nocopy/0. 0. 0./0. ROT  
```
translate then rotate a grid

<hr>

[Click here for demos](../demos/description_rotatept.md)
