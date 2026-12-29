---
title: Example  rotatept 
tags: example rotatept
---

# Example ROTATEPT 

The objective is to use the **rotatept** command to modify a point distribution by rotation.

The output is three GMV files: the original point distribution, a rotation by `phi` about the z axis, and then
one by `theta` about the y axis.


LaGriT Input Command File [lagrit_input_rotatept](input/lagrit_input_rotatept.txt)

<img width="990" src="../commands/figures/rotatept_demo.svg" alt="The points before, after phi 30, and after theta 15">


### Initial point distribution

```
cmo/create/abc/tet
createpts/rtz/9,5,2/0.,0.,0./10.,360.,2./1,1,1/
pset/rays/seq/1,0,0
zq/xic/pset,get,rays
```

### Rotation about the z axis (phi)

```
rotatept/pset,get,rays/nocopy/0.,0.,0./0./30.
```

### Then rotation about the y axis (theta)

```
rotatept/pset,get,rays/nocopy/0.,0.,0./15./00.
```

The points at x > 0 go down and those at x < 0 go up; the arms stay straight. (Until December 2026 all four arms were bent down, away from the z axis.) How `theta` and `phi` are applied is shown on the page [**`rotatept`**](../commands/ROTATEPT.md).
