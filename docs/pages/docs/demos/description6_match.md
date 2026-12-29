---
title: "Demo: addmesh / match"
tags: addmesh match
---

# Demo: addmesh / match

[**`addmesh / match`**](../commands/ADDMESH.md#match) moves, turns and scales a mesh so that three of its points come to three points of another mesh, and joins the two. Here a shell is made of 36 copies of one piece.

<a href="output/addmesh_match.svg"><img width="980" src="output/addmesh_match.svg" alt="Result of addmesh / match"></a>

LaGriT input file: [lagrit_input_match.txt](input/lagrit_input_match.txt)

## Step 1. One piece

The piece has 3 x 3 x 4 hexes and 80 vertices. Its last face is turned by 30 degrees and 0.94 times as large as its first face. Three corners of the first face are the vertices 1, 4 and 13; the same corners of the last face are 65, 68 and 77.

## Step 2. Add copies

```
cmo / copy / mo_shell / mo_piece
addmesh / match / mo_shell / mo_shell / mo_piece / 65 68 77 / 1 4 13
addmesh / match / mo_shell / mo_shell / mo_piece / 145 148 157 / 1 4 13
```

Each copy comes with its vertices 1, 4 and 13 on the last face of the shell. The vertices of mo_piece are added after those of mo_shell, so the numbers of the last face grow by 80 with each copy. The input file has 35 of these lines, and changes the `itetclr` of the piece before each of them. mo_piece itself does not move.

## Step 3. One vertex where two pieces meet

```
filter / 1 0 0 / 1.e-6
rmpoint / compress
resetpts / itp
```

The faces of two pieces have 16 vertices each at the same places. After this step the shell has 2320 vertices, 35 x 16 less than 36 x 80.

[Back to the demos of addmesh](main_addmesh.md)
