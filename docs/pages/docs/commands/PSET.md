---
title: "PSET"
tags: pset node selection
---

# PSET (Point Set) 

-------------------

Associate a name with a point set based on various geometric and logical operators. Manipulate point sets. Output point sets.
 

By convention, `ifirst,ilast,istride` syntax represents a range selection defined either by a set of points from ifirst to ilast, with increments of istride (1 by default). A set selection can also be defined with **pset,get,** `pset_name` where `pset_name` has been defined by the following **`PSET`** commands. Most commands with the syntax `ifirst,ilast,istride` can also use **pset,get,** `pset_name`.
 
The following are the syntax and parameter definitions, click on options in table or scroll down the page.


|    |    |    |    |
| :------ | :---------- | :------ | :---------- | 
| [**`attribute`**](#attribute) | [**`constraints`**](#constraints) | [**`delete`**](#delete) | [**`eltset`**](#eltset) |
| [**`geom`**](#geom) | [**`list`**](#list) | [**`logicals`**](#logicals) | [**`materials`**](#materials) |
| [**`region`**](#region) | [**`seq`**](#seq) | [**`surface`**](#surface) | [**`write`**](#write) |
| [**`zone`**](#zone) | [names and limits](#names) | | |

<hr>

### Names and limits <a name="names"></a>

- **A name used again starts from an empty set.** If `pset_name` exists, its old members are removed before the new ones are put in; nothing is merged. To add to a set, use **`union`** with the set itself: `pset/a/union/a b`. The old members are read first when a set is used in its own definition.
- **Nothing found: the set is empty.** The same after an ERROR in the command, such as a region that does not exist, so that later commands can not use the old members by mistake.
- **A command changes only the set it names.**
- **A mesh object can hold 64 psets.** Each vertex has one 64-bit integer (attribute `isetwd`), with one bit for each set. The 65th pset is refused with an ERROR; it is not made, the other sets do not change, and LaGriT goes on. Remove a set that is no longer needed with **`delete`**, and there is room for a new one. (LaGriT V3.4.0 and earlier: 64 psets also, but an option that found nothing could leave the old members in the set.)
- A set keeps its vertices when others are removed from the mesh with [**`rmpoint / compress`**](RMPOINT.md), and goes along with **`cmo / copy`** and the binary files of **`dump / lagrit`**.


### **`attribute`** <a name="attribute"></a>
<pre>
<b>pset</b>/pset_name/<b>attribute</b>/attribute_name/ifirst,ilast,istride/[<b>eq</b> or <b>ne</b> or <b>lt</b> or <b>le</b> or <b>gt</b> or <b>ge</b>] / value
</pre>

forms a pset from points in selected range which have the specified value for a node based attribute. 
If the optional comparator field is given; that operation is used to compare the attribute value to the requested value. 
Without it the value must be equal.
Note the comparator fields and the value can swap argument order.

The attribute must have a value for every vertex. An attribute can be integer or real and the value can be written either way (3 or 3.0). For an attribute of rank more than 1 (a vector), a vertex is in the set when the comparison is true for at least one of its values. The attribute name **imd** compares the material with the name of an **mregion**.

*This option was previously named zq in old releases*.


### **`constraints`** <a name="constraints"></a>
<pre>
<b>pset</b>/pset_name/<b>constraints</b>/ num_constraints 
</pre>
forms a pset of nodes having the specified number of constraints.  The node's **icr** value is used as an index to the **icontab** attribute which gives the number of constraints.  [See Mesh Object](../meshobject.md) for an explanation of the **icontab** entries.



### **`delete`** <a name="delete"></a>
<pre>
<b>pset</b>/pset_name/ <b>delete</b>
</pre>
removes a previously defined pset from current mesh object


### **`eltset`** <a name="eltset"></a>
<pre>
<b>pset</b>/pset_name/ <b>eltset</b> / element_set_name
</pre>
forms a pset of nodes in the element set with the name `element_set_name`.



### **`geom`** <a name="geom"></a>
<pre>
<b>pset</b>/pset_name/<b>geom / xyz</b> /ifirst,ilast,istride/ xl,yl,zl / xu,yu,zu/ xcen,ycen,zcen

<b>pset</b>/pset_name/<b>geom / rtz</b> /ifirst,ilast,istride/ r1,t1,z1 / r2,t2,z2/ xcen,ycen,zcen

<b>pset</b>/pset_name/<b>geom / rtp</b> /ifirst,ilast,istride/ r1,t1,p1 / r2/t2/p2/ xcen,ycen,zcen
</pre>
forms a pset from all points inside a geometric shape as defined in the following options:

-  **xyz** forms a pset from all points inside a box whose corners are xl,yl,zl and xu,yu,zu relative to the geometry center at xcen,ycen,zcen. Vertices on the faces of the box are in the set.

-  **rtz** forms a pset of nodes within the cylinder or cylindrical shell given by radius r1 to r2, angle theta t1 to t2 and height z1 to z2.

-  **rtp** forms a pset of nodes within the sphere, sperical shell or sperical section given by radius r1 to r2, and angles theta t1 to t2 and angles phi p1 to p2.  [See  Conventions](../conventions.md) for an explanation of angles theta and phi.

While a local coordinate system is on ([**`coordsys`**](COORDSY.md)), the numbers are in that system.
    


### **`list`** <a name="list"></a>
<pre>
<b>pset</b>/pset_name/<b>list</b> 

<b>pset</b> /  / <b>list</b> 
</pre>
list all nodes in `pset_name`, on the screen and in the output file. If the 2nd argument is empty, list the names of all psets of the mesh object; **pset/list** does the same.




### **`logicals`**  <a name="logicals"></a>
<pre>
<b>pset</b>/pset_name/ <b>union</b> / pset1 pset2 [ pset3 ... ]
<b>pset</b>/pset_name/ <b>inter</b> / pset1 pset2 [ pset3 ... ]
<b>pset</b>/pset_name/ <b>not</b> / pset1 [ pset2 pset3 ... ]
</pre>
logical operations on previously defined psets. Each takes a list of any number of psets, separated by blanks or commas:

- **`union`**: the vertices in at least one of the listed psets.
- **`inter`**: the vertices in every one of the listed psets.
- **`not`** with one pset: the vertices not in it. With two or more: the vertices in pset1 and in none of the others, so **`not`**/p1/p2 means p1 and (not(p2)).

One command can list up to 64 psets, the most a mesh object can hold.

In LaGriT V3.4.0 and earlier, **`not`** with one pset could damage others: when `pset_name` was already there, or took the place of a deleted one, all vertices were put into every pset made after it, without a message.


### **`materials`** <a name="materials"></a>
<pre>
<b>pset</b>/pset_name/ <b>materials</b> or <b>mats</b> / num_materials / [ifirst,ilast,istride]
</pre>
forms a pset of the vertices where `num_materials` materials meet. It counts the child vertices at the same place, so use it after [**`settets`**](SETTETS.md) has made a vertex for each material on the interfaces; before that every vertex has one material.



### **`region`** **`mregion`** <a name="region"></a>
<pre>
<b>pset</b>/pset_name/<b>region</b> or <b>mregion</b> / region_name / [ifirst,ilast,istride]
</pre>
will return all nodes that are in the specified region or mregion as given by its `region_name`. Without a range all vertices are tested.




### **`seq`** <a name="seq"></a>
<pre>
<b>pset</b>/pset_name/ <b>seq</b> /ifirst,ilast,istride
</pre>
forms a pset of the nodes defined by ifirst, ilast, istride;
the special syntax,: 1,0,0 refers to all nodes and 0,0,0 refers to the last set of nodes created.



### **`surface`** <a name="surface"></a>
<pre>
<b>pset</b>/pset_name/ <b>surface</b> / surface_name / [ifirst,ilast,istride]
</pre>
identifies nodes on the specified surface as indicated by defining surface_name.  The following keywords for surface_name can be used:

- **-all-** will identify nodes on all and any surfaces.
- **-interface-** will identify all nodes on interfaces.
- **-boundary-** will idendtify nodes on external boundary surfaces.




### **`write`** <a name="write"></a>
<pre>
<b>pset</b>/ pset_name or <b>-all-</b> / <b>write</b> / file_name[.vertexset] / [<b>ascii</b> or <b>binary</b>]
</pre>
write or dump a pset node list to a file, options are **ascii** or **binary**.


### **`zone`** **`zonn`** <a name="zone">
<pre>
<b>pset</b> / name or <b>-all-</b> / <b>zone</b> or <b>zonn</b> / file_name[.zone or .zonn] / [<b>ascii</b>] [zone_number]
</pre>
write pset node list to a file (FEHM Flow and Transport code zone file format). By default the zone_number is a number 1-n where n is the number of psets defined in the mesh object. Specify a number value for a single zone file with the zone_number option. 



### zq (deprecated)
<pre>
<b>pset</b>/pset_name / <b>zq</b> / attribute_name / ifirst,ilast,istride / value / [<b>eq</b> or <b>ne</b> or <b>lt</b> or <b>le</b> or <b>gt</b> or <b>ge</b>]
</pre>
the old name of [**`attribute`**](#attribute); it does the same.

  
  
## EXAMPLES

    pset/apset/seq/1,0,0/

associate the pset name apset with all points.

    pset/apset/seq/0,0,0/

associate the pset name apset with the last set of nodes created.

    pset/apset/ union /pset1,pset2,pset3

associate the pset name apset with the set of nodes which belong to at least one of pset1, pset2, pset3.

    pset/apset/ inter / pset1,pset2,pset3

 associate the pset name apset with the set of nodes which belong to pset1, and pset2, and pset3.

     pset/apset/ not /pset1,pset2,pset3

 associate the pset name apset with the set of nodes which belong to pset1, and do not belong to pset2, and do not belong to pset3 pset/apset/not/pset1 associate the pset name apset with the set of nodes which do not belong to pset1


      pset/list/

 list the names of all psets
 
     pset/mypset/list
     
 output the list the node numbers of the members of mypset to the screen and the log file outx3dgen

      pset/mypset/write/file_name.vertexset/ascii

 Write list of nodes in pset mypset to an ascii file named file_name.vertexset
 
      pset/-all-/write/root_name/ascii
      
Write list of nodes in all psets. root_name is treated as a root name and each pset is written to a separate file beginning with that root. For example, if you have psets named pset1 and pset2, they will be written to files called root_name_pset1.vertexset and root_name_pset2.vertexset.

    pset/mypset/zone/file_name.zone/ascii

 Write list of nodes in pset mypset to an ascii file named file_name.zone in FEHM zone file format. The zone number will be 1 if this is the first pset for the mesh object. 
 
         pset/mypset/zone/file_name.zone/ascii 42

Write list of nodes in pset mypset to an ascii file named file_name.zone in FEHM zone file format. The zone number will be 42 as specified.

        pset/apset/attribute/itp/1,0,0/10/ge
        
 associate the name apset with the points whose type field(itp1) has value greater than or equal to 10 (these would be boundary nodes).
 
      pset/apset/ inter / pset1,pset2,pset3

 associate the pset name apset with the set of nodes which belong to pset1, and pset2, and pset3.

      pset/p1/attribute/zic/1,0,0/gt 1.0
      pset/p2/attribute/zic/1,0,0/lt 10.0
      pset/pboth/ inter / p1 p2
      
      pset/p1/attribute/zic/ 1,0,0 /gt 1.0
      pset/pboth/attribute/zic/ pset,get,p1 / lt 10.0
      

associate the name pboth with all nodes that have zic values between 1.0 and 10.0, note both sets of commands have the same result.
  
    pset/mypset/geom/rtz/pset,get,oldpset/0.,0.,0./10.,360.,10.  

associate the name mypset with the nodes that are members of the pset oldpset and which fall inside the cylinder of radius 10 and height 10 and whose axis is the z-axis.

    pset/spset/surface/s1/1,0,0

associate the name spset with the set of nodes that lie on the surface s1.

    pset/spseta/surface/s2/pset,get,spset
    
associate the name spseta with the set of nodes that lie on the surface s2 and which are members of the pset spset  This command and the previous command would identify the nodes that are on the intersection of surfaces s1 and s2 and give the name spseta to these nodes.

    pset/mypset/constraints/3

associate the name mypset with the set of nodes that have 3 constraints ( normally the set of nodes that lie on 3  constrained surfaces -- surfaces of type reflect or intrcons)


[Click here for demos](../demos/main_pset.md)
