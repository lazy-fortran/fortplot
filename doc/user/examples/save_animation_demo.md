title: Animation

Frames from `FuncAnimation` saved as MP4 through ffmpeg.

```fortran
{!example/fortran/animation/save_animation_demo.f90!}
```

Run it with `fpm run --example save_animation_demo`. It writes its files to `output/example/fortran/animation/`. Without ffmpeg it writes each frame as a PNG file.
