# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project uses date-based versioning (`YYYY.MM.PATCH`).

## [Unreleased]

- `fig%svg_text(text)` gives a figure as an `<svg>` element for a web page, in
  the colours of the page. `room` sets the pixels around the axes.
- SVG figures draw a line as one element, so dash patterns run along the whole
  line and files are smaller, and labels with `<`, `>` or `&` are escaped.
- Documentation site built with fdoc through `fo doc`: user guide, developer
  guide, API reference and an example gallery whose figures the build
  generates. FORD, its Python requirements and the Fortran page generator are
  removed.
- PNG and PDF figures widen the left margin to fit long y tick labels set with
  `set_yticks`, so categorical labels of horizontal bar charts are no longer
  clipped at the left edge.

## 2026.11.0 (2026-11-14)

- Matplotlib-style plotting from Fortran with self-contained PNG, PDF, SVG and
  ASCII backends: line, scatter, contour, pcolormesh, bar, histogram, error
  bar, subplot and 3D plots, Unicode and mathtext labels, and animations.
- Citation metadata and one documentation tree.
