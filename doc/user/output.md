title: Output and animation

## File formats

`savefig(filename)` picks the backend from the extension. None of them needs
an external library or a display.

| Extension | Backend | Output |
|---|---|---|
| `.png` | raster | anti-aliased image with its own PNG encoder |
| `.pdf` | vector | embedded TrueType text |
| `.svg` | vector | for browsers and editors |
| `.txt` | text | characters for a terminal, ASCII by default |

`savefig_with_status(filename, status)` returns a status code instead of
stopping on failure. The [DPI example](examples/dpi_demo.html) sets the
resolution of raster output.

`fig%svg_text(text)` returns a figure as an `<svg>` element to be put into a web
page. It has no background and takes the text colour of the page, so it fits a
light and a dark one. `data-area` (left, top, width, height) and `data-view`
(x from and to, y from and to) let a script find the data below the pointer.
`room=[left, right, above, below]` sets the pixels around the axes of a figure
without subplots, for charts on small screens.

## Text output

The text backend draws axes, ticks and labels as plain characters. Unicode
braille characters raise the resolution of lines and scatter points: each
character cell holds a grid of 2 by 4 dots.

```fortran
type(figure_t) :: fig
call fig%initialize(80, 24)
call fig%set_text_charset('braille')
call fig%add_plot(x, y)
call fig%savefig('plot.txt')
```

The [text heat map example](examples/ascii_heatmap_demo.html) shows the
output.

## Showing a figure

`show()` opens the figure in a viewer when a graphical session is available
and prints text output otherwise. Batch programs only need `savefig`. See the
[display example](examples/display_demo.html).

## Animation

`FuncAnimation(update, frames, interval, fig)` calls `update(frame)` for each
frame, and `save_animation(anim, filename, fps, status)` writes the frames.

| Extension | Needs |
|---|---|
| `.mp4`, `.avi`, `.mkv` | [ffmpeg](https://ffmpeg.org) on the `PATH` |
| `.txt` | nothing, text frames |

A `.txt` animation replays in the terminal:

```bash
fpm run --target fortplot_play_text -- movie.txt --fps 24 --loop
```

Complete programs: [line animation](examples/save_animation_demo.html),
[3D animation](examples/3d_animation_demo.html) and
[probability density](examples/probability_animation_demo.html).
