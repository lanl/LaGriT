
Example 1: test using sort.

 The objective is to use the **sort** command to obtain some statistics
 of a point distribution.

 The output consists of one standard out file that contains the results
 of the **sort/bins**, **sort/index**, and **sort/rank** commands.

 [lagrit_input_sort](input/lagrit_input_sort.txt)

Output Results:

Initial point distribution

<img width="480" src="output/demo_sort.svg" alt="Five vertices">

| vertex | x, y | `bins`: i_index, j_index | `index`: i_index, j_index | `rank`: i_index, j_index |
| :---: | :---: | :---: | :---: | :---: |
| 1 | 0, 0 | 1, 1 | 4, 1 | 2, 1 |
| 2 | 1, 0 | 2, 1 | 1, 3 | 3, 3 |
| 3 | 2, 0 | 3, 1 | 2, 2 | 5, 2 |
| 4 | 0, 1 | 1, 2 | 5, 5 | 1, 5 |
| 5 | 1, 1 | 2, 2 | 3, 4 | 4, 4 |

`bins`: the number of the column (i) and of the row (j). `index`: the first number is the vertex that comes first in the order of x (i) or y (j). `rank`: the place of the vertex in that order.
