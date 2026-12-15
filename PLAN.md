# fortplot delivery plan

fortplot moves onto the shared packages of the lazy-fortran stack and keeps no
copies of their code. Its plotting interface and outputs stay as they are.

## F1: shared formats

- [ ] Deflate and zlib from [fortzip](https://github.com/lazy-fortran/fortzip).
- [ ] PNG encoding from [fortimg](https://github.com/lazy-fortran/fortimg).
- [ ] TrueType from [fortfont](https://github.com/lazy-fortran/fortfont),
      replacing fortplot's port of stb_truetype.
- [ ] PDF output on [fortpdf](https://github.com/lazy-fortran/fortpdf).

Acceptance: the example gallery renders as before (PNG within the existing
pixel tolerance, PDF and SVG text equal), and fortplot no longer contains a
deflate, PNG encoder, TrueType engine or PDF object writer of its own.

## F2: drawing through fortgfx

- [ ] Raster, ASCII and braille output through the scene of
      [fortgfx](https://github.com/lazy-fortran/fortgfx) and its CPU and
      terminal targets. Text stays real characters in terminal output.

Acceptance: the text-backend examples match their current output, and
fortplot's own raster and braille code is gone.
