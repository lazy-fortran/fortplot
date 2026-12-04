title: Moving from pyplot-fortran

[pyplot-fortran](https://github.com/jacobwilliams/pyplot-fortran) writes a
Python script for Matplotlib. fortplot draws the figure itself. Its `figure_t`
methods follow pyplot-fortran, but axis limits, scales and labels are separate
calls, as in Matplotlib.

| Task | pyplot-fortran | fortplot |
|---|---|---|
| set up | `plt%initialize(grid, xlabel, ylabel, title, legend, ...)` | `fig%initialize(width, height)`, then `fig%set_xlabel`, `fig%set_ylabel`, `fig%set_title`, `fig%grid(.true.)` |
| lines | `plt%add_plot(x, y, label, linestyle, ..., xlim, xscale, istat)` | `fig%add_plot(x, y, label, linestyle, color)`, then `fig%set_xlim`, `fig%set_xscale` |
| bars | `plt%add_bar(x, height, label, width, bottom, color, ...)` | `fig%bar(x, heights, width, bottom, label, color)` |
| histogram | `plt%add_hist(x, label, ..., bins, normed, cumulative, istat)` | `fig%hist(data, bins, density, label, color)` |
| contours | `plt%add_contour(x, y, z, ..., filled, cmap, colorbar, istat)` | `fig%add_contour(x, y, z, levels, label)`, filled: `fig%add_contourf(x, y, z, levels, cmap, show_colorbar, label)` |
| error bars | `plt%add_errorbar(x, y, label, linestyle, xerr, yerr, ...)` | `fig%errorbar(x, y, xerr, yerr, xerr_lower, xerr_upper, yerr_lower, yerr_upper, ...)` |
| scatter | none | `fig%scatter(x, y, s, c, marker, colormap, ...)` |
| surface | `plt%plot_surface(x, y, z, ...)` | `fig%add_surface(x, y, z, label, colormap, show_colorbar, ...)` |
| save | `plt%savefig(filename, pyfile, dpi, ..., istat)` | `fig%savefig(filename)` or `fig%savefig_with_status(filename, status)` |

Differences:

- Histograms take `density` (current Matplotlib) instead of `normed`.
- Error bars can be asymmetric, with `capsize` and `capthick` as in
  Matplotlib.
- `add_contour_filled` is an alias of `add_contourf`.
- The file extension selects the format: `.png`, `.pdf`, `.svg` or `.txt`.
- Errors are reported by a status argument or a log message, not by `istat`.
- No Python installation is needed.
