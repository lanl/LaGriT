---
title: MODE
tags: mode
---

# MODE

----------------------


The MODE Command  sets up several optimization options, and chooses between short and full reports.


# SYNTAX

<pre>
<b>mode/discrete</b>/surface_cmo/tolldamage

<b>mode/adaption_field</b>/field_name

<b>mode/recon/geom</b> <b>delaunay adaption</b>

<b>mode/verbose</b>/<b>on</b> | <b>off</b>
</pre>
  

### Discrete optimization

**`discrete`**/surface_cmo/tolldamage
 
If this mode is set, **refine**, **smooth**, **merge** will
   require any operation that involves nodes on the specified surface
   to result in a mesh whose surface nodes are also members of the
   `surface_cmo`.

A mesh object attribute associated with the 3d mesh named
   discrete_optimize will be created and its value will be the name
   of the surface mesh object.
 
  
### Error adaption

**`adaption_field`** / field_name
 
If this mode is set, optimization operations will be based on
   reducing error.  A mesh object attribute associated with the 3d
   mesh named 'adaption_field' will be created and it's value will
   be the name of the field.
 
  
### Reconnection

**`recon/geom`**

**`recon/delaunay`**

**`recon/adaption`**
 
 Setting this mode will determine the criterion used to
   [reconnect](RECON.md) the mesh.  The default mode is
   **delaunay** and setting mode to **delaunay** will cause recon to
   attempt to create a [delaunay mesh](CONNECT1.md).  Setting mode
   to **geom** will reconnect to increase inscribed radii of
   elements.  Setting mode to adaption will reconnect to reduce
   solution error.  The parameter `field_name` must be set with the
   **`mode/adaption_field`** command.

 

### Verbose

**`verbose`**/**`on`** | **`off`**

Many commands end with a short report: what came out, one line for each check, and every number only if a check is not OK. With **`mode/verbose/on`** they print every line, and LaGriT's own commands inside them. The prompt `Enter a command` is for a person who types; with an input file it is printed only with **`on`**. The default is **`off`**. It holds from that line of the input on, for the screen and for the file lagrit.out, which always say the same. The files that a command writes are the same either way.

The commands with a short report are **`stack/layers`**, **`hextotet`**, [**`condition/thin_units`**](CONDITION.md), **`extract/surfmesh`**, [**`compute/plc_check`**](COMPUTE.md#plc_check), [**`createpts/conforming_voronoi`**](createpts/createpts_conforming_voronoi.md), [**`connect`**](CONNECT1.md), [**`compute/cv_check`**](COMPUTE.md#cv_check), [**`dump/fehm`**, **`dump/stor`**, **`dump/pflotran`**](dump/DUMP3.md) and [**`dump/control_volume`**](dump/DUMP_CONTROL_VOLUME.md).

If something goes wrong and the reason is not clear, put this line in front of the command and run again:

```
mode/verbose/on
```

## EXAMPLES

```
mode/adaption_field/solution

mode/recon/adaption
```
  

 
