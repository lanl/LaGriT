Example 1: test using triangulate to create a 2d mesh.

 The objective is to use the **triangulate** command to create a mesh
 on a polygonal point distribution.

 The output consists of four gmv files, two showing the original point
 distributions, two showing the respective triangulations.


LaGriT Input Command file: [lagrit_input_tri](input/lagrit_input_tri.txt)

LaGriT Output Log: [lagrit_output_tri](output/lagrit_output_tri.txt)


The points are in the file [input_concave.inp](input/input_concave.inp), counterclockwise from vertex 1 to vertex 7. Without vertex 7 the polygon is convex.

<img width="980" src="output/demo_triangulate.svg" alt="Two polygons and their triangles">
