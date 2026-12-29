---
title: EXTRACT 
tags: extract 
---


# EXTRACT

--------------

This command makes a 2D mesh object (a surface) from a 3D mesh object: a
plane, an isosurface, a material interface, the network of all interfaces,
or the outside.

### Cell types

| form | &nbsp;&nbsp;&nbsp;&nbsp;tet&nbsp;&nbsp;&nbsp;&nbsp; | &nbsp;&nbsp;&nbsp;&nbsp;hex&nbsp;&nbsp;&nbsp;&nbsp; | &nbsp;&nbsp;&nbsp;&nbsp;prism&nbsp;&nbsp;&nbsp;&nbsp; | &nbsp;&nbsp;&nbsp;&nbsp;pyramid&nbsp;&nbsp;&nbsp;&nbsp; | &nbsp;&nbsp;&nbsp;&nbsp;mixed&nbsp;&nbsp;&nbsp;&nbsp; | &nbsp;&nbsp;&nbsp;&nbsp;tri, quad&nbsp;&nbsp;&nbsp;&nbsp; |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: |
| **`plane`** | yes | yes | yes | yes | yes | no: ERROR |
| **`isosurf`** | yes | yes | yes | yes | yes | no: ERROR |
| **`intrface`** | yes | yes | yes | yes | yes | yes, makes lines |
| **`intrfac2`** | yes | yes | yes | yes | yes | yes, makes lines |
| **`network`** | yes | yes | yes | yes | yes | yes, makes lines |

For `surfmesh` see [**`extract/surfmesh`**](dump/EXTRACT_SURFMESH.md). `plane` and
`isosurf` make a mesh object of triangles, of quads, or, if the surface has
both, a hybrid one.

### Which way the normals point

The normal of a cell is given by the right-hand rule and the order of its
vertices.

- **`plane`**: along the normal of the plane. For `threepts` that is the right-hand rule for points 1, 2, 3; for `ptnorm` it is `xn,yn,zn`; for `abcd` it is (a,b,c); for `axes` it is (1/xv, 1/yv, 1/zv).
- **`isosurf`**: toward increasing values of the field, along its gradient.
- **`intrface`**, **`intrfac2`**: out of `region1`.
- **`surfmesh`**: out of the material.

Until December 2026 `plane` and `isosurf` gave normals the other way, against
what this page said. An input file that uses the direction of such a surface,
for example with [**`extrude`**](extrude.md) or
[**`offsetsurf`**](OFFSETSURF.md), now goes the other way: turn the normal of
the plane around to get the old surface.

## SYNTAX 

<pre>
<b>extract/ plane /threepts </b>/ x1,y1,z1/x2,y2,z2/x3,y3,z3/1,0,0/cmoout/cmoin

<b>extract/plane/ ptnorm </b>/ x1,y1,z1/xn,yn,zn/1,0,0/cmoout/cmoin

<b>extract/plane/ axes </b>/ xv,yv,zv/1,0,0/cmoout/

<b>extract/plane/ abcd </b>/ a,b,c,d/ 1,0,0/cmoout/cmoin

<b>extract/isosurf </b>/ attribute/value/ 1,0,0/cmoout/cmoin

<b>extract/intrface </b>/ region1/1,0,0/cmoout/cmoin

<b>extract/intrfac2 </b>/ region1/region2/1,0,0/cmoout/cmoin

<b>extract/network </b>/ 1,0,0/cmoout/cmoin

<b>extract/surfmesh </b>/ 1,0,0/cmoout/[cmoin] [<b>external</b>]
</pre>

The following options are available:

- **`plane/threepts/`** plane may be defined by three points in the plane  `x1,y1,z1/x2,y2,z2/x3,y3,z3`

- **`plane/ptnorm`**/ plane defined by vector normal to the plane `x1,y1,z1` and `xn,yn,zn`

- **`plane/axes`**/  three points on the axes of the space `xv,yv,zv`

- **`plane/abcd`**/ `a,b,c,d` are the coefficients of the plane equation ax + by + cz + d = 0

- **`isosurf`**/ the surface where `attribute` has this `value`. The attribute must have one number, real or integer, at every vertex. A vector or tensor, a text, or an attribute of the cells is refused with an ERROR; for the length of a vector, make a new attribute with [**`math`**](MATH.md) from its components (see the last example).

- **`intrface`**/ An interface is defined by the material(s) bounding the interface `region1`

- **`intrfac2`**/ `region1` [`region2`] are the material numbers or the material region (mregion) names whose interface is to be extracted. Use `-all-` to extract from all interfaces. 

- **`network`** A network is defined as the material interface network from the mesh object. Unlike the other extract forms, this extracts the "parent" interface and not the "child" interface, and ignores boundaries. The output cmo also contains a new attribute "map" which maps nodes in the output cmo to (parent) nodes in the input cmo. This is supposed to work for 2D meshes (tri, quad, or hybrid) in 2D or 3D and 3D meshes (tet, pyr, pri, hex or hybrid).

- **`surfmesh`** extracts the boundary and interface surfaces of a mesh. The keyword `external` will not extract interior interfaces. See full description at [**`extract/surfmesh`**](dump/EXTRACT_SURFMESH.md).

`cmoout` and `cmoin` are the new output mesh object name and source input mesh object name.

`1,0,0` is the selection of vertices ifirst,ilast,istride (or pset,get,name). `intrface`, `intrfac2` and `network` use it: a face is taken if all its vertices are selected. `plane` and `isosurf` ignore it and always work on the whole mesh.

If the surface does not meet the mesh, LaGriT says "Nothing found for new mesh object" and the new mesh object is empty.

`plane` and `isosurf` take the memory they need. If the temporary arrays would be larger than 4 GB, the command stops with an ERROR before it makes them. That is a surface of 6 to 8 million vertices.


## EXAMPLES

```
extract/plane/threepts/0.,50.,0./1.,50.,0./1.,50.,1./1,0,0/2dmesh/mo_mesh
```

```
define / XVEC / 1.0
define / YVEC / 2.0
define / ZVEC / 3.0
extract /plane /ptnorm/ XP YP ZP / XVEC YVEC ZVEC / 1 0 0 / mo_extract / mo_hex
```

```
extract / isosurf / dfield_1 / 0.0 /1,0,0/ mo_iso1 / mohex
```

The surface where the length of the vector (va, vb, vc) is 2.5. The three
components are squared in place.

```
cmo / addatt / mo / vmag / VDOUBLE / scalar / nnodes
math / multiply / mo / va / 1,0,0 / mo / va / mo / va
math / multiply / mo / vb / 1,0,0 / mo / vb / mo / vb
math / multiply / mo / vc / 1,0,0 / mo / vc / mo / vc
math / add / mo / vmag / 1,0,0 / mo / va / mo / vb
math / add / mo / vmag / 1,0,0 / mo / vmag / mo / vc
math / power / mo / vmag / 1,0,0 / mo / vmag / 0.5
extract / isosurf / vmag / 2.5 / 1,0,0 / mo_iso2 / mo
```

## DEMO

		cmo/create/3dmesh/

		* add an attribute to contain a field for refinement and extraction
		cmo/addatt/3dmesh/boron
		cmo/modatt/3dmesh/boron/ioflag/gx/
		cmo/modatt/3dmesh/boron/interp/linear/

		*  simple unit cube divided into 2 region by a horizontal plane
		surface/cube/reflect/box/.0,.0,.0/1.,1.,1./
		surface/mid/intrface/plane/0.,0.,.5/1.,0.,.5/1.,1.,.5/
		region/r1/ le cube and le mid /
		mregion/m1/ le cube and lt mid /
		region/r2/ le cube and gt mid /
		mregion/m2/ le cube and gt mid /

		* start out with just a few nodes
		createpts/xyz/3,3,3/0.,0.,0./1.,1.,1./1,1,1/
		setpts
		search
		settets

		* put some values on the field
		doping/gaussian/boron/set/1,0,0/xyz/0.0,0.0,0.0/1.,0.,0./0.5/ &
		3.23e+20/0.063/

		* use refine to add more detail - note only linear interpolation
		* between the few original nodes - one would never really do this
		without

		* recalculating the field on the finer mesh
		refine/maxsize///edge/1,0,0/0.01,0.0,0.0/
		recon
		refine/constant/boron/linear/edge/1,0,0/1.3+20/
		recon

		* extract a plane
		extract/plane/threepts/0.,0.,0./1.,0.,0./1.,0.,1./1,0,0/2dmesh/3dmesh
		pset/p1/geom/xyz/0.,0.,0./.5,.5,.5/

		* extract a plane - note pset is ignored!
		extract/plane/threepts/0.,0.,0./1.,0.,0./1.,0.,1./pset,get,p1/2dm1/3dmesh
		dump/gmv/gmv.3dm/3dmesh/
		dump/gmv/gmv.2dm/2dmesh/
		dump/gmv/gmv.2d1m/2dm1/
		cmo/select/3dmesh

		* refine some more
		refine/constant/boron/linear/edge/1,0,0/1.3+20/
		recon

		* now get an isosurface
		extract/isosurf/boron/1.0e+20/1,0,0/2dm2/3dmesh
		dump/gmv/gmv.2dm2/2dm2

		* get the boundary of one region
		extract/intrface/m1/1,0,0/2dm3/3dmesh
		dump/gmv/gmv.2dm3/2dm3

		* get the interface between two regions
		extract/intrfac2/m1/m2/1,0,0/2dm4/3dmesh
		dump/gmv/gmv.2dm4/2dm4

		* try the network option
		extract/network/1,0,0/2dm5/3dmesh
		dump/gmv/gmv.2dm5/2dm5

		* get the surface mesh - note interface plane is included
		extract/surfmesh/1,0,0/2dm6/3dmesh
		dump/gmv/gmv.2dm6/2dm6
		finish
