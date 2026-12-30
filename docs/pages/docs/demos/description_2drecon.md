
 Example 1: reconnect points in a 2d geometry

  The objective is to reconnect a set of existing nodes (2
  dimensional) using the command **recon**. The command rearranges connections in the mesh to ensure that the Delaunay criterion is satisfied, or to
  improve triangle shapes.
  The output is output_2drecon1.inp, the input mesh, and output_2drecon2.inp,
  the reconnected mesh.

Input: [LaGriT_input_2drecon](input/lagrit_input_2drecon.txt)

<img width="980" src="output/demo_2d_recon.svg" alt="A skewed mesh before and after recon">
