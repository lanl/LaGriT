
# read/lagrit #

Reads a LaGriT restart file, written by [**`dump / lagrit`**](commands/DUMP2.md#lagrit): all mesh objects in it with their attributes, psets and eltsets, and the geometry.

## SYNTAX ##

<pre>
<b>read / lagrit</b> / file_name

<b>read</b> / filename.<b>lg</b> or filename.<b>lagrit</b>
</pre>

LaGriT finds out if the file is ascii or binary. A mesh object name and the words **`ascii`** or **`binary`** may follow, as in older input files; they are not used.

- All mesh objects in the file are read, with their own names. A mesh object with the same name is replaced. The last one read is the current mesh object.
- The geometry (surfaces, regions, mregions) and the global values, such as `time`, of the file replace those of the run. The geometry of the current mesh object is the current one.
- Files written by older versions of LaGriT can be read: ascii files have 13 digits there, and 17 now.
- A binary file can be read only on computers with the same byte order as the one that wrote it.
- If the file is not a LaGriT restart file, is not complete or does not exist, an ERROR is written. Mesh objects before the damaged part are kept.


## EXAMPLES ##

```
read / lagrit / file1.lg
read / file1.lg
```

Both read all mesh objects in file1.lg.
