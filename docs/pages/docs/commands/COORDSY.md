---
title: COORDSYS 
tags: coordsys, coordinate system
---


# COORDSYS

--------------------------

This routine defines a local coordinate system to be in effect until
  another coordinate system is defined or the normal coordinate system
  is reset. The new coordinate system is defined by specifying an
  origin, a point on the new x-z plane and a point on the new z-axis.
  These points are specified in the normal coordinate system. The
  options available in ioption are:
 

## SYNTAX

<pre>
<b>coordsys</b>/ <b>define</b> /x0,y0,z0/xx,xy,xz/zx,zy,zz/

<b>coordsys</b>/ ioption
</pre>

**`normal`** return to the normal coordinate system

**`save`** save the current coordinate system for recall

**`restore`** recall the last saved coordinate system

**`define`** define a new local coordinate system

`x0,y0,z0` is the location of the new origin, `xx,xy,xz` is a
  point on the new x-z plane and `zx,zy,zz` is a point on the new
  z-axis. These points are defined with the normal coordinate system,
  and used only with the **`define`** option. The three points must not be
  on one line; if they are, there is an ERROR and nothing changes.

## WHAT IT CHANGES

Coordinates in these commands are taken in the local system:
[**`createpts`**](createpts.md) **xyz**, **rtz**, **rtp**, **random** and **brick**,
[**`quadxy`**](QUADXY.md), [**`quadxyz`**](QUADXYZ1.md), [**`rm`**](RM.md),
[**`rmsphere`**](RMSPHERE.md) and [**`surface`**](SURFACE.md). Vertices that
are already in the mesh object do not move. [**`trans`**](TRANS.md),
[**`scale`**](SCALE.md), [**`rotatept`**](ROTATEPT.md) and
[**`rotateln`**](ROTATELN.md) always use the normal system.

(Until December 2026 **createpts/brick** ignored the local system, and
**quadxy** and **quadxyz** put only their first vertices in it.)

## EXAMPLE

```
coordsys / define / 1. 2. 3. / 1. 3. 3. / 2. 2. 3.
createpts / brick / xyz / 5,5,9 / 0. 0. 0. / 1. 1. 4. / 1 1 1
coordsys / normal
```
A block that begins at (1, 2, 3). Its local x goes along the normal +y, its
local z along +x, and so its local y along +z. The block is 4 long in x.



