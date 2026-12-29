---
title: SCALE
tags: scale
---

# SCALE

-------------------------------------

Scale a point distribution according to the scale factors. 

## SYNTAX

<pre>
<b>scale</b>/range/ <b>relative</b> /<b>xyz rtz rtp</b>/iscale,jscale,kscale/xcen,ycen,zcen

<b>scale</b>/range/ <b>absolute</b> /<b>xyz rtz rtp</b>/iscale,jscale,kscale/xcen,ycen,zcen

<b>scale</b>/range/ <b>radius</b> /<b>rtz rtp</b>/radius,0,0/xcen,ycen,zcen
</pre>


`range` is the selection of points designated by node numbers for ifirst,ilast,istride or **pset**,get,pname. 1,0,0 will select all.


**`absolute`** scaling factors are constants added on to the existing coordinates.  That is, absolute is really a translation rather than a rescale. Angles are added in degrees. (Until December 2026 they were taken as radians.)


**`relative`** scaling factors are unitless multipliers with reference to geometric center `xcen,ycen,zcen`. 


**`radius`** moves every point straight away from, or toward, the center to the distance `radius`: from the line x = xcen, y = ycen for **rtz**, from the point `xcen,ycen,zcen` for **rtp**. The other two numbers are not used.


`xcen,ycen,zcen` is the center, 0,0,0 if it is left out. **absolute** with **xyz** does not use it.


`iscale,jscale,kscale` are the scale factors according to `geometry` type:
- **`xyz`** Cartesian coordinates. iscale,jscale,kscale = x, y, z
- **`rtz`** Cylindrical coordinates. iscale,jscale,kscale =  radial, theta,  z. Theta is the angle in the XY-plane from the x-axis, 0 to 360 degrees.
- **`rtp`** Spherical coordinates. iscale,jscale,kscale = radial, theta, phi. Theta is the angle from the z-axis, phi the angle in the XY-plane from the x-axis.



## EXAMPLES

```
scale/1,0,0/ absolute / rtz / 0. 30. 0.
```
Turn the points by 30 degrees about the z-axis.

```
scale/1,0, 0/ relative / xyz / 0.3048 0.3048 0.3048
```
Convert coordinates from feet to meters.


```
scale / 1 0 0 / relative / xyz / 10. 10. 1.
math/sin/CMO_OBJ/zic/1,0,0/CMO_OBJ/yic

scale / 1 0 0 / relative / xyz / 0.1 0.1 0.1
trans / 1 0 0 / 0. 0. 0. / 0. 0. 0.5
cmo / printatt / -def- / -xyz- / minmax
```
Use the math math and scale commands to set the z coordinates to make the shape of a sin() wave. 
First use scale to make x and y coordinates to 0-10 so the sin(y) goes through complete 2pi cycles.
Set z(i)=sin(y(i)). A final scale factor is applied and the surface is translated up so all z values are above 0.

