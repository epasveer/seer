## Array 3D Visualizer

### Introduction

The Array 3D Visualizer shows the contents of three variables, that are arrays, in a 3D chart. One array supplies the X values, one the Y values, and one the Z values.

There are different chart styles (scatter, line, surface, wireframe, surface + wireframe, heat map) and the chart can be decorated with contour lines, drop lines, wall projections, and a color scale.

The Array 3D Visualizer is made up of 3 main parts:

* Input parameters
* Values table
* Chart area

### Input parameters

There are always three rows, one for each axis: X, Y, and Z. The axis of a row can't be changed. Each row has:

* Variable name. The name should resolve to an address.
* Number of elements. The total length of the array.
* Array offset. How many elements to initially skip. Default 0 (start at the beginning of the array).
* Array stride. How the elements are accessed in the array. Default 1 (use every element). 2 would access every second element.
* Array data type.
* Refresh.

The 'Auto' checkbox refreshes all three arrays at each stopping point.

By having array offset and array stride, it's possible to handle the case of a single array containing X/Y/Z points as alternating X, Y, and Z values. Use the same variable for all three rows with a stride of 3 and offsets of 0, 1, and 2.

### Data layout

The three arrays can be combined in one of two ways.

* Grid. X has 'nx' values, Y has 'ny' values, and Z has 'nx × ny' values, one for each X,Y pair. This is the usual layout for a function of two variables, z = f(x,y). The surface follows the grid directly.
* Scattered. X, Y, and Z each have N values. Element 'i' of each array makes one point. A surface is built by joining the X,Y points into triangles (a Delaunay triangulation). If the arrays have different lengths, the shortest length is used. If X or Y is not given, the element index is used for it.

The 'Layout' selector chooses the layout:

* Auto. Grid if Z has exactly 'nx × ny' elements, otherwise Scattered.
* Grid. Always Grid. A message is shown if the sizes don't match.
* Scattered. Always Scattered.

For the Grid layout, the 'Z order' selector says how the Z array is laid out in memory:

* Z[y][x]. One row of X values for each Y value. 'z[j*nx + i] = f(x[i], y[j])'. This is a C array declared as 'double z[ny][nx]'.
* Z[x][y]. One row of Y values for each X value. 'z[i*ny + j] = f(x[i], y[j])'. This is a C array declared as 'double z[nx][ny]', or a Fortran array 'z(ny,nx)'.

The current layout is shown at the bottom of the chart area.

### Values table

This part of the Visualizer shows the array values as three columns: X, Y, and Z. The number of rows in a column is the number of elements in that array.

Note, the array offset and array stride is taken into account.

Each column in the table will have a title, which reflects the axis, the variable name, and the array offset and stride:
```
    X &array:0:1
```

### Chart area

This area shows the 3D chart. The chart can be modified with:

* Chart title. Add a title to the top of the chart.
* Style
    * Scatter. Each point is drawn as a marker, colored by its Z value.
    * Line. Points are joined in array order (Scattered layout), or each Y row is drawn as a line (Grid layout).
    * Surface. A shaded surface, colored by Z.
    * Wireframe. Only the edges of the surface.
    * Surface + Wireframe. A shaded surface with its edges drawn on top.
    * Heat map. A top-down view of the surface, colored by Z.
* Colors. The color map used for Z values (Viridis, Plasma, Jet, Cool-warm, Grayscale).
* Contours. Lines of constant Z. They can be drawn on the surface, on the floor of the chart, or both. The number of contour levels can be set. For a heat map, contours are drawn on the map.
* Drop lines. A line from each point down to the floor. Helps to see the depth of scatter and line charts.
* Projections. The data's shadow on the three back walls of the chart.
* Color scale. Show the Z color scale.
* View. Jump to an Isometric, Top, Front, or Side view.
* Reset view.
* Print the chart.

### Operation

The chart area can be interactive in these ways:

* LMB drag. Rotate the chart.
* Shift+LMB drag. Move the chart around. (LMB drag alone for a heat map.)
* '+', '-', mouse scroll button. Zoom in or out of the chart.
* 'esc'. Reset the view.
* Hover over a point to see its index and X, Y, and Z values.

Large charts are drawn with less detail while they are being rotated. The full detail returns when the mouse button is released.
