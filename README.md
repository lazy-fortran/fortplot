# fortplot

[![Docs](https://img.shields.io/badge/docs-lazy--fortran.github.io%2Ffortplot-blue.svg)](https://lazy-fortran.github.io/fortplot/)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24223523.svg)](https://doi.org/10.5281/zenodo.24223523)

Fortran plotting library with a Matplotlib-style interface and its own PNG,
PDF, SVG and text backends, free of external graphics libraries.

**Documentation:** <https://lazy-fortran.github.io/fortplot/>

- [User guide](https://lazy-fortran.github.io/fortplot/page/user/index.html):
  installation, plotting calls, output formats and the example gallery
- [Developer guide](https://lazy-fortran.github.io/fortplot/page/developer/index.html):
  build, tests, architecture and releases
- [API reference](https://lazy-fortran.github.io/fortplot/lists/modules.html):
  modules, types and procedures

## Install

Add fortplot to the `fpm.toml` of your project:

```toml
[dependencies]
fortplot = { git = "https://github.com/lazy-fortran/fortplot" }
```

CMake projects use `FetchContent`, as shown in the
[user guide](https://lazy-fortran.github.io/fortplot/page/user/index.html).

## First plot

```fortran
program first_plot
    use fortplot, only: wp, figure, plot, xlabel, ylabel, title, legend, savefig
    implicit none
    integer :: i
    real(wp) :: x(201)

    x = [(0.05_wp*real(i - 1, wp), i=1, size(x))]
    call figure()
    call plot(x, sin(x), label="sin(x)")
    call plot(x, cos(x), label="cos(x)", linestyle="--")
    call xlabel("x")
    call ylabel("y")
    call title("First plot")
    call legend()
    call savefig("first_plot.png")
end program first_plot
```

![Sine and cosine drawn by the program above](https://lazy-fortran.github.io/fortplot/media/first_plot.png)

The file extension passed to `savefig` selects the backend: `.png`, `.pdf`,
`.svg` or `.txt`.

## Citation and licence

Cite fortplot through its Zenodo record,
[doi:10.5281/zenodo.24223523](https://doi.org/10.5281/zenodo.24223523), which
resolves to the latest release. Citation metadata is in
[CITATION.cff](https://github.com/lazy-fortran/fortplot/blob/main/CITATION.cff).

Christopher Albert maintains fortplot. Ingo Peball contributed font discovery
on openSUSE, local font overrides, and build and Windows test fixes.
fortplot is distributed under the
[MIT licence](https://github.com/lazy-fortran/fortplot/blob/main/LICENSE).
Third-party fonts, algorithms and adapted sources keep their notices in
[thirdparty/LICENSE](https://github.com/lazy-fortran/fortplot/blob/main/thirdparty/LICENSE).
