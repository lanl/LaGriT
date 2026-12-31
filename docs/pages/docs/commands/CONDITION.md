---
title: CONDITION
tags: condition, thin_units, thin, conditioning, voronoi, pinch out
---

<a name="top" style="scroll-margin-top: 90px;"></a>

# CONDITION

-----------------------

Condition (modify) the geometry of a model so that its volume can be meshed with [conforming Voronoi](#conforming_voronoi) cells, and with a reasonable number of them.

Very thin geometry needs a large number of very small Voronoi cells, above all where a layer [pinches out](#pinch_out) over a long distance or where surfaces meet at a very small angle. In many applications, especially geologic models for flow and transport calculations, an exact match to the geologic model is not necessary. This command modifies the geometry by a few rules that keep the main features of the model and make it suitable for conforming Voronoi meshing.

There is one option so far, `thin_units`: where a unit is thinner than a distance you choose, that part of it is given to the units next to it. It works on tets, and on triangles for a model in 2D.

| jump to | |
|---|---|
| [Background](#why_condition) | conforming Voronoi cells, and why thin rock is expensive |
| [When to use it](#when_to_use) | layers that [pinch out](#pinch_out), other cases, and when not to |
| [Choosing t_min](#choosing_t_min) | cells against rock that changes its unit |
| [Syntax](#syntax_condition) | the command and its options |
| [What it does](#what_it_does) | the rules, step by step |
| [Good to know](#good_to_know) | input that works best, limits |
| [Example](#condition_example) | a complete input file |

<a name="why_condition" style="scroll-margin-top: 90px;"></a>

## BACKGROUND

<a name="conforming_voronoi" style="scroll-margin-top: 90px;"></a>

**Conforming Voronoi cells.** The Voronoi cell of a mesh vertex is all the space that is nearer to it than to any other vertex. Control volume codes such as FEHM compute on these cells, and each cell has the properties of one unit. In an ordinary mesh the cells at the surface between two units are partly in one unit and partly in the other. In a conforming Voronoi mesh the faces of the cells lie on that surface, so every cell is in one unit only. To get this, the vertices near a surface are placed in pairs, one on each side at the same distance: the face between the two cells is then on the surface. ([`createpts / conforming_voronoi`](createpts/createpts_conforming_voronoi.md) makes them, and its page shows what they are good for; [`compute / cv_check`](COMPUTE.md#cv_check) measures how well a mesh conforms.)

**Why thin rock is expensive.** The two vertices of a pair must be nearer to their piece of surface than to anything else in the model. So where a unit is thin, the cells in it and on both sides of it can only be about as large as it is thick. Over the same area, half the thickness takes about four times as many cells. Where a unit pinches out its thickness goes to zero, and the number of cells has no limit. The smaller the angle at which two surfaces meet, the longer the thin part is.

<img width="760" src="figures/condition_voronoi.svg" alt="A cut through the Voronoi cells of a wedge between two units. Without conditioning the cells get smaller and smaller toward the thin end; with it they are all about the same size.">

The model of the [example](#condition_example), cut in the middle, with the same largest cell size in both. The part of unit 2 that was given away is a quarter of its volume, and the mesh has a fifth of the cells.

The same wedge with a thinner and thinner end, not conditioned:

| thin end of the unit | Voronoi cells |
|---:|---:|
| 0.4 | 3,825 |
| 0.2 | 6,343 |
| 0.1 | 10,678 |
| 0.05 | 19,122 |
| 0.025 | 35,170 |

Each time the end is half as thick the number of cells nearly doubles, and nearly all the new ones are in a small part of the model. (0.05 is the model of the figure, with other triangles on the same surfaces.)

**Why it is worth changing the model.** The cells in the thin parts cost memory and time, their small volumes can force small time steps, and they are often not where the answer of a flow calculation is decided. The surfaces of a geologic model are interpolated between data points, and the last meters of a unit that thins out are often known less well than they are drawn.

[Return to the top](#top)

<a name="when_to_use" style="scroll-margin-top: 90px;"></a>

## WHEN TO USE IT

<a name="pinch_out" style="scroll-margin-top: 90px;"></a>

**The main case: a layer that pinches out.** When surfaces are stacked into layers and one of the layers (materials) pinches out, that layer goes from a finite thickness to zero. The surfaces above and below it meet there at a small angle, and the layer gets thinner and thinner toward the line where they meet. This is exactly the kind of feature that `condition` is made to remove.

<img width="760" src="figures/condition_pinch_out.svg" alt="Three cuts through a layer that pinches out. As stacked it ends in a long thin edge that opens at 1.2 degrees. With a pinch distance it still goes to zero, within one grid cell. After condition it ends in a wall.">

`stack / layers / ... / pinch, xthick` does not remove it. It sets the thickness to zero where the layer is thinner than xthick, so the layer still goes from a finite thickness to zero, only over a shorter distance: one grid cell. The angle depends on the grid. In the figure it is 32 degrees, but layers pinched at 50 m on a grid of 250 m columns still open at only 11 degrees. `condition` ends the layer in a wall that is about `over` x `t_min` high, whatever the grid is. There is no need for a pinch distance before `condition`: stack with `pinch 0.`, which only keeps the surfaces from crossing.

`condition` is not only for stacks. It works on any tet mesh, in any direction, and on all units together.

**Use it** when

- layers pinch out, or are cut off at a small angle by an unconformity or a fault;
- [`compute / plc_check / t_min`](COMPUTE.md#plc_check) says `NOT fit to mesh` at the smallest thickness you can afford to resolve;
- a conforming Voronoi mesh of the model would have far too many cells, or its smallest cells are far smaller than the calculation needs. The same thin parts give tiny, flat tets in any tet mesh that follows the surfaces.

**Think first** when

- **a thin unit controls the flow**, such as a confining layer or a thin fast path. Where it is thinner than `t_min` it is taken away, and the units above and below it touch there: a barrier gets a hole. The command never makes a unit thicker to keep it. Use a `t_min` below the thickness of that unit, or represent it in another way in the flow model. The printed report shows what each unit lost, and which ones are gone;
- the surfaces themselves have to stay exactly as they are, for example to compare with another code on the same geometry.

**It does not repair a model.** Holes, triangles that are there twice and materials that do not agree have to be put right first; `compute / plc_check` finds them.

**Where it goes in the work**

1. Make a tet mesh with a material for each unit (`stack / layers`, `stack / fill` and `hextotet`, for example). Where layers pinch out, some tets have no volume: remove them with `filter / 1,0,0`, `rmpoint / zero_volume` and `rmpoint / compress`.
2. `extract / surfmesh`, then `compute / plc_check / t_min`: is there anything too thin?
3. `condition / thin_units`.
4. `extract / surfmesh` and `compute / plc_check / t_min` again, on the new mesh.
5. Place the Voronoi vertices from these surfaces with [`createpts / conforming_voronoi`](createpts/createpts_conforming_voronoi.md), then `connect / exact / noadd` and `dump / fehm`. [Example 3](createpts/createpts_conforming_voronoi.md#example_pinch) of that page is the whole way, from the stack of sheets to the FEHM files. 

**In 2D** the steps are the same with triangles instead of tets, but without `plc_check`, which is for 3D only, and `connect / noadd` is enough. [Example 1](createpts/createpts_conforming_voronoi.md#example_layers) of the same page does it: a geologic section with four layers, two of which pinch out, with pictures before and after.

[Return to the top](#top)

<a name="choosing_t_min" style="scroll-margin-top: 90px;"></a>

## CHOOSING t_min

A smaller `t_min` keeps more of the geology and takes more cells. A piece of a geologic model, 5 x 5 km and six units, some of which pinch out:

| t_min | Voronoi cells | rock that changes its unit | units that are gone |
|---:|---:|---:|---|
| 100 m | 24,984 | 1.9% | 2 of 6 |
| 75 m | 29,724 | 1.6% | 2 of 6 |
| 50 m | 70,910 | 0.84% | none |
| 35 m | 138,368 | 0.33% | none |
| 25 m | 200,403 | 0.16% | none |
| not conditioned | not finished: stopped at 2 million points on the surfaces | 0 | none |

The other settings are the same in all of them; the cells grow to 400 m away from the surfaces. Here half the `t_min` takes about three times as many cells.

- Start from the thinnest rock that matters to the calculation, not from the thinnest in the model.
- Look at the units that are gone and at the percentages in the report. If a unit that matters lost too much, use a smaller `t_min`.
- The command takes about a second for models of this size, so trying several values is cheap. Always start again from the original mesh, not from a conditioned one.

[Return to the top](#top)

<a name="syntax_condition" style="scroll-margin-top: 90px;"></a>

## SYNTAX

<pre>
<b>condition / thin_units</b> / mo_out / mo_in / <b>t_min</b>, distance /
                       [<b>over</b>, factor] / [<b>prefer</b>, unit [unit ...]]
</pre>

- `mo_out`: the new mesh object, with the same kind of cells as `mo_in`. It is replaced if it is there already, and it is the current mesh object afterward.
- `mo_in`: a mesh object of tets, or of triangles for a model in 2D. Triangles must all have the same z. A unit is all cells with the same `itetclr`, which must be over 0. `mo_in` is not changed.
- `t_min`, distance: the smallest thickness that is kept.
- `over`, factor: a unit is cut where it is this many times `t_min` thick, 1 to 3, default 1.6. Larger: a Voronoi mesh made later has fewer cells, but more rock changes its unit.
- `prefer`, unit, ...: units that take a thin part first. The first one on the list that touches a piece along at least a quarter of its surface gets it.

The keywords can come in any order. Without `t_min` the command is refused.

[Return to the top](#top)

<a name="what_it_does" style="scroll-margin-top: 90px;"></a>

## WHAT IT DOES

1. **Thickness.** For every unit, at each of its vertices: the distance through the unit to the part of its surface that faces the vertex. It is measured once, on the model as it came.
2. **Cut.** A unit that is thinner than `t_min` somewhere is cut where it is `over` x `t_min` thick, so the end that is left is not thin itself. Where thin units lie on each other, the cut goes through all of them, so that their pieces have the same outline.
3. **Give away.** Each piece of a thin part goes to a unit next to it: the first on the list `prefer`, else the one that can take the most of the part. Where that unit ends, the rest goes to the next one. A unit that is thin everywhere is gone.
4. **Small bits.** What is left where two cuts cross, and separate pieces of a unit smaller than a cube (2D: a square) of side 2 x `t_min`, go to the unit they share the most surface with.

The surfaces between the units do not move, and the total volume stays the same. The only new surfaces are the cuts. No direction, layer or box is assumed.

`mo_out` has the vertices of `mo_in` and new ones on the cuts; `itetclr` is the new unit of each cell. Triangles face the same way as in `mo_in`, +z or -z by the right-hand rule (+z if they did not all face one way). `imt1` and `itp1` match it: at a vertex between units, `imt1` is the largest of them. Child vertices (from `settets`) become one with their parent. Other attributes of `mo_in` are not carried over.

The command prints each unit's volume (2D: area) before and after, and how much went from which unit to which.

Inside, a 2D model is made into a strip of tets, 2 x `t_min` wide, and one side of the result comes back. So both kinds follow the same rules.

[Return to the top](#top)

<a name="good_to_know" style="scroll-margin-top: 90px;"></a>

## GOOD TO KNOW

- Look at the result with [`compute / plc_check / t_min`](COMPUTE.md#plc_check), as in the example. It checks more than the thickness: also short lines and sharp wedges. A few places can be left.
- Best are tets from stacked layers, where the vertices above and below a thin unit face each other: stack sheets of triangles, `stack / fill`, then `hextotet / 3` (each prism into 3 tets, no new vertices). Hexes with `hextotet / 24` work as well; the vertices it adds inside a layer do not bend the wall.
- A model can be turned any way: the result is the same. Where vertices do not face each other (their places on the two sides of a thin unit are not related), the cut is in the right place, but its wall is less clean and small thin places can be left. `compute / plc_check / t_min` shows them.
- Steep layers need columns that are not much wider than the layers are thick. If they are, vertices face each other across columns, the cuts get jagged, and thin places can be left.
- Do not use `settets` on `mo_out` before `extract / surfmesh`: it can change the units of tets again.

[Return to the top](#top)

<a name="condition_example" style="scroll-margin-top: 90px;"></a>

## EXAMPLE

A layer (unit 2) that is 0.05 thick on one side and 0.85 on the other. Nothing may be thinner than 0.265.

```
* four flat sheets of quads, 8 x 2; two of them made to slope
cmo / create / s1 / / / quad
quadxy / 17,5 / 0. 0. 0. / 8. 0. 0. / 8. 2. 0. / 0. 2. 0. / 1,1,1
createpts / brick / xyz / 17,5,1 / 1,0,0 / connect
cmo / setatt / s1 / imt / 1,0,0 / 1
cmo / setatt / s1 / itetclr / 1,0,0 / 1
cmo / copy / s2 / s1
cmo / setatt / s2 / zic / 1,0,0 / 1.
cmo / copy / s3 / s1
math / multiply / s3 / zic / 1,0,0 / s3 / xic / 0.1
math / add / s3 / zic / 1,0,0 / s3 / zic / 1.05
cmo / copy / s4 / s1
cmo / setatt / s4 / zic / 1,0,0 / 3.
dump / avs / s1.inp / s1
dump / avs / s2.inp / s2
dump / avs / s3.inp / s3
dump / avs / s4.inp / s4
* three units between them; the middle one is 0.05 to 0.85 thick
cmo / create / mo_stack
stack / layers / avs / s1.inp,1 / s2.inp,2 / s3.inp,3 / s4.inp,3
stack / fill / mo_hex / mo_stack
hextotet / 24 / mo_tet / mo_hex
* nothing thinner than 0.265
condition / thin_units / mo_out / mo_tet / t_min, 0.265
* is it fit to mesh now?
extract / surfmesh / 1,0,0 / mo_plc / mo_out
compute / plc_check / mo_plc / t_min, 0.265
dump / avs / tet.inp / mo_tet
dump / avs / out.inp / mo_out
```

The report of `condition`:

```
condition / thin_units: mo_tet, parts thinner than 0.265 go to a neighbor
    unit   volume before    volume after    change
       1    1.600000E+01    1.600000E+01      0.00%
       2    7.200000E+00    5.418517E+00    -24.74%   (all to 3)
       3    2.480000E+01    2.658148E+01      7.18%
  3.7% of the model changed its unit.
  mo_out: 4704 tets, 1252 vertices; now the current mesh object
CONDITION thin_units: Done.
```

and `compute / plc_check` ends with `RESULT: GOOD, fit to mesh`.

<img width="760" src="figures/condition_thin_units.svg" alt="A cut through the three units before and after: the thin left part of the middle unit belongs to the upper unit afterward, and the middle unit ends in a straight wall">

The unit is cut where it is 1.6 x 0.265 = 0.424 thick. Its thin part has more surface in common with unit 3 than with unit 1 (its lower side is flat, its upper side slopes), so unit 3 gets it. With `prefer, 1` unit 1 would.

The Voronoi cells of this model, before and after, are in the figure under [Background](#why_condition).

This is case co16_manual of `test/suite/test_condition`. Case co17_pinch_out there is the layer that pinches out.

[Return to the top](#top)
