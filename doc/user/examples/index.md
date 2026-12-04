title: Examples
ordered_subpage: basic_plots.md
                 styling_demo.md
                 legend_demo.md
                 grid_demo.md
                 scale_examples.md
                 disconnected_lines.md
                 annotation_demo.md
                 scatter_demo.md
                 errorbar_demo.md
                 boxplot_demo.md
                 bar_chart_demo.md
                 pie_chart_demo.md
                 fill_between_demo.md
                 contour_demo.md
                 pcolormesh_demo.md
                 streamplot_demo.md
                 quiver_demo.md
                 polar_demo.md
                 3d_plotting.md
                 subplot_demo.md
                 twin_axes_demo.md
                 datetime_axis_demo.md
                 mathtext_demo.md
                 unicode_demo.md
                 dpi_demo.md
                 ascii_heatmap_demo.md
                 display_demo.md
                 save_animation_demo.md
                 3d_animation_demo.md
                 probability_animation_demo.md

Each page shows a complete program and the figures it writes. The documentation build runs every program that writes a figure, so the figures follow the current code.

## Lines and axes

- [Line plots](basic_plots.html): Lines with the procedural interface, saved as PNG, PDF and text.
- [Line styles and markers](styling_demo.html): Line styles, marker types and format strings such as `"--o"`.
- [Legends](legend_demo.html): Legend entries and the four corner positions.
- [Grid lines](grid_demo.html): Major and minor grid lines.
- [Axis scales](scale_examples.html): Logarithmic and symmetric logarithmic axes.
- [Gaps in lines](disconnected_lines.html): A NaN in the data splits a line into separate segments.
- [Annotations](annotation_demo.html): Text placed in data coordinates.

## Statistics and categories

- [Scatter plots](scatter_demo.html): Marker colour and size mapped to data.
- [Error bars](errorbar_demo.html): Symmetric and asymmetric error bars in x and y.
- [Box plots](boxplot_demo.html): Box-and-whisker plots of several samples.
- [Bar charts](bar_chart_demo.html): Grouped, stacked and horizontal bars with both interfaces.
- [Pie charts](pie_chart_demo.html): Exploded wedges, percentage labels and start angle, with both interfaces.
- [Filled regions](fill_between_demo.html): Shading between two curves, with both interfaces.

## Fields and 3D

- [Contours](contour_demo.html): Line and filled contours with custom levels and colormaps.
- [Colour meshes](pcolormesh_demo.html): `pcolormesh` with several colormaps and data of both signs.
- [Streamlines](streamplot_demo.html): Streamlines of a two-dimensional vector field.
- [Vector arrows](quiver_demo.html): Arrows of a vector field, with and without scaling.
- [Polar plots](polar_demo.html): Curves on polar axes with colours, line styles and markers.
- [3D plots](3d_plotting.html): 3D lines, scatter points and surfaces.

## Layout and text

- [Subplots](subplot_demo.html): Grids of 2 by 2 and 1 by 3 panels.
- [Twin axes](twin_axes_demo.html): Second x and y axes with `twinx` and `twiny`.
- [Date axes](datetime_axis_demo.html): `datetime_t` values with formatted tick labels.
- [Math text](mathtext_demo.html): Mathematical notation between dollar signs in titles, labels and legends.
- [Unicode text](unicode_demo.html): Greek letters and symbols in labels and titles.

## Output

- [Resolution](dpi_demo.html): Output size and DPI for raster and vector files.
- [Text heat maps](ascii_heatmap_demo.html): Heat maps rendered as characters for a terminal.
- [Showing figures](display_demo.html): `show_viewer` opens a PDF viewer, and `show` falls back to text output without a graphical session.
- [Animation](save_animation_demo.html): Frames from `FuncAnimation` saved as MP4 through ffmpeg.
- [3D animation](3d_animation_demo.html): A rotating 3D Lissajous curve saved as MP4 and as text frames.
- [Probability density animation](probability_animation_demo.html): A Gaussian density whose width changes from frame to frame.
