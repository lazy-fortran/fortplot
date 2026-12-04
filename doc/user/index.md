title: User guide
ordered_subpage: examples
                 output.md
                 pyplot-fortran.md

## Installation

fpm:

```toml
[dependencies]
fortplot = { git = "https://github.com/lazy-fortran/fortplot" }
```

CMake:

```cmake
include(FetchContent)
FetchContent_Declare(fortplot
    GIT_REPOSITORY https://github.com/lazy-fortran/fortplot
    GIT_TAG main)
FetchContent_MakeAvailable(fortplot)
target_link_libraries(your_target PRIVATE fortplot::fortplot)
```

Complete project templates for fpm and CMake are in
[example/user_compilation_examples](https://github.com/lazy-fortran/fortplot/tree/main/example/user_compilation_examples).
The [front page](../../index.html) shows a first program and its figure.

## Two interfaces

`use fortplot` gives both.

| Interface | Calls | Use for |
|---|---|---|
| Procedural | `figure`, `plot`, `title`, `savefig`, ... act on a current figure | scripts, Matplotlib `pyplot` habits |
| Object | `type(figure_t) :: fig`, then `fig%add_plot`, `fig%set_title`, `fig%savefig`, ... | several figures at once, plotting inside a library |

The [bar chart](examples/bar_chart_demo.html),
[pie chart](examples/pie_chart_demo.html) and
[fill between](examples/fill_between_demo.html) examples draw the same plot
with both interfaces. Plotting data are `real(wp)` arrays, with the kind `wp`
exported by `fortplot`.

## Plot calls

| Call | Plot | Example |
|---|---|---|
| `plot(x, y, linestyle="r--o")` | lines and markers | [basic plots](examples/basic_plots.html), [styling](examples/styling_demo.html) |
| `scatter(x, y, s=sizes, c=colors)` | scatter, bubbles | [scatter](examples/scatter_demo.html) |
| `errorbar(x, y, yerr=err)` | error bars | [error bars](examples/errorbar_demo.html) |
| `bar(x, heights)`, `barh` | bar charts | [bar chart](examples/bar_chart_demo.html) |
| `hist(data, bins=20)`, `boxplot(data)` | distributions | [box plot](examples/boxplot_demo.html) |
| `pie(values)` | pie chart | [pie chart](examples/pie_chart_demo.html) |
| `fill_between(x, y1, y2)` | shaded band | [fill between](examples/fill_between_demo.html) |
| `contour(x, y, z)`, `contour_filled` | contours | [contour](examples/contour_demo.html) |
| `pcolormesh(x, y, z)` | colour mesh | [pcolormesh](examples/pcolormesh_demo.html) |
| `streamplot(x, y, u, v)`, `quiver` | vector fields | [streamplot](examples/streamplot_demo.html), [quiver](examples/quiver_demo.html) |
| `polar(theta, r)` | polar axes | [polar](examples/polar_demo.html) |
| `add_3d_plot(x, y, z)`, `add_surface` | 3D lines and surfaces | [3D](examples/3d_plotting.html) |
| `subplot(rows, cols, index)` | panel grids | [subplots](examples/subplot_demo.html) |

The format string `"r--o"` in `linestyle` combines a colour (`r g b c m y k w`), a line
style (`- -- : -.`) and a marker (`o s x + * D`). Axes take `xlim`, `ylim`,
`set_xscale("log")`, `grid`, `legend`, `twinx` and `twiny`. Labels accept
LaTeX-style mathematics between dollar signs, such as `"$\alpha^2$"`
([math text](examples/mathtext_demo.html)).

## Labelled arrays

The module `fortplot_fortarray` plots `data_array_t` values from
[fortarray](https://github.com/lazy-fortran/fortarray) and takes the axis
label from the array:

```fortran
use fortarray,          only: data_array_t, data_array
use fortplot,           only: figure_t, wp
use fortplot_fortarray, only: plot

type(data_array_t) :: field
type(figure_t) :: fig

field = data_array([2.0_wp, 3.0_wp, 5.0_wp], ["radius"], name="samples")
call fig%initialize()
call plot(fig, field)
```

CMake builds omit the adapter with `-DFORTPLOT_BUILD_FORTARRAY_ADAPTER=OFF`.
fpm fetches fortarray in any case, because fpm dependencies apply to the whole
package.

## Matplotlib agreement

The default style follows Matplotlib. Tests compare geometry, markers, error
bars, ticks and mathematical text against Matplotlib, but full visual parity is
not established. The [verification scope](../developer/visual-parity.html)
lists what is checked and the known differences.
