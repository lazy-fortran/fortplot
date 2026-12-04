title: Rendering verification

The default style targets Matplotlib's default appearance. PNG and PDF output
must reproduce data geometry, limits, ticks, layout, marker sizes, colours and
the structure of mathematical text. Font family and rasteriser differences are
recorded separately. Full visual parity is not established.

## Front ends

| Component | Role |
|---|---|
| fortplot | Fortran plotting calls, plot specification reader, PNG, PDF, SVG and text renderers |
| [mplvega](https://github.com/lazy-fortran/mplvega) | Python `pyplot`-style interface that writes Vega-Lite specifications, renders HTML and optionally renders through fortplot |
| [fortnb](https://github.com/lazy-fortran/fortnb) | experimental Fortran notebooks with figure capture |
| `packages/` | separately buildable parts of the renderer |

The Python front end writes a JSON specification in a subset of
[Vega-Lite](https://vega.github.io/vega-lite/) with extensions for scalar and
vector fields. HTML output goes through Vega-Lite and Vega, and PNG and PDF
output through the `fortplot_render` executable. Fortran programs call fortplot
directly. Both paths are tested separately, because Vega symbols differ from
Matplotlib markers: a Vega diamond has other dimensions at the same nominal
size, and a Vega cross is a filled polygon. The reader honours
`autosize.contains: "padding"` so that the total canvas keeps the requested
size ([Vega-Lite size contract](https://vega.github.io/vega-lite/docs/size.html#autosize)).

## Checks

The checks compare fresh fortplot output with Matplotlib. Python and
Matplotlib are needed only for these checks, not by the library.

```sh
python3 -m pip install -r scripts/requirements-visual.txt
make build
make test-ci
make verify-artifacts
make verify-matplotlib-primitives
make verify-matplotlib-parity
```

`verify-matplotlib-primitives` is required in Linux CI. It checks, in PNG and
PDF:

- every supported marker in two sizes, and zero-area markers
- horizontal and vertical error-bar caps, solid stems and separate line and
  error colours
- Adobe Symbol glyph codes and advances, nested math glyph sizes, fraction and
  radical rules, and equivalent math syntax
- PDF page size at several DPI values, outward major and minor ticks, log
  ticks, JSON canvas size and Vega symbol geometry
- CSS line widths and opacity, irregular and single-cell meshes, and all ten
  standard legend positions
- quiver polygons, inverse scale, physical units, clipping and zero-length
  vectors, compared with Matplotlib `PolyCollection` paths

PDF output is rasterised at 300 DPI for marker measurements and PNG output is
measured at the default 100 DPI. Measurements stay in physical units, and
pages are never resized to hide size errors.

`verify-matplotlib-parity` renders 13 paired figures with Matplotlib defaults:
lines, scatter, bars, histograms, error bars, log axes, markers and dashes,
grids, filled bands, subplots, sub- and superscripts, fractions and radicals.
It checks each coloured component, the axes geometry, the position of each
label and the math rules. A missing file, size mismatch, missing series or
moved label fails the check. This target still fails on the known differences
below.

References use `matplotlib.rcParamsDefault` in an isolated context, so user
styles and `matplotlibrc` do not affect them. Reports and comparison images go
to `output/visual-audit/`. Each comparison image shows Matplotlib, fortplot
and the amplified difference.

## Known differences

- contour levels and colourbars
- streamplots and box plot defaults
- mixed 3D rendering, and 3D output in PDF
- size of nested radicals and positioning of whole formulas
- raster meshes extend past their data when the axes limits are wider
- line opacity is blended against white, so overlapping colours differ
- a different font family can change the `loc="best"` legend position
