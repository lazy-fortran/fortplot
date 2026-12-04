title: Developer guide
ordered_subpage: visual-parity.md
                 releases.md
                 container.md

Rules for changes and pull requests are in
[CONTRIBUTING.md](https://github.com/lazy-fortran/fortplot/blob/main/CONTRIBUTING.md).

## Build and test

```bash
make build      # fpm build
make test       # full fpm test suite
make test-ci    # the suite run in CI
make example    # run every example, output in output/example/fortran/
fpm test --target <name>
```

CMake builds the same library for downstream projects:

```bash
cmake -S . -B build/cmake
cmake --build build/cmake
```

## Documentation

```bash
fo doc
```

`fo doc` builds and runs the examples listed under `[extra.fo.doc]` in
`fpm.toml` inside `build/doc-media/`, then runs
[fdoc](https://github.com/jacobwilliams/fdoc) with the settings under
`[extra.fdoc]`. The site is written to `build/doc/`.

| Source | Becomes |
|---|---|
| `README.md` | front page |
| `doc/` | user and developer guides |
| `!>` and `!!` comments in `src/` | API reference |
| `example/fortran/` | example gallery, which includes the example sources |

A new gallery example needs a page in `doc/user/examples/`, an entry in that
directory's `index.md` and its target name under `[extra.fo.doc]`.

## Source layout

Most applications use only `use fortplot`.

| Module or directory | Purpose |
|---|---|
| `fortplot` (`src/core/`) | public interface, `figure_t`, `wp`, animation exports |
| `fortplot_figure_core` (`src/figures/core/`) | figure objects, implemented in submodules |
| `fortplot_matplotlib` (`src/interfaces/`) | procedural calls and current-figure state |
| `fortplot_fortarray` (`src/interfaces/`) | optional adapter for labelled arrays |
| `fortplot_animation` (`src/animation/`) | animation frames and saving |
| `src/backends/` | PNG, PDF, SVG and text output |
| `src/text/` | fonts, annotations and mathematical text |
| `src/plotting/`, `src/rendering/` | data geometry and rendering |
| `src/spec/` | reader and renderer for plot specifications |
| `src/testing/` | test fixtures and output helpers |

The PNG encoder, the zlib compressor, the PDF and SVG writers and the TrueType
rasteriser are part of fortplot and have no external dependencies.
