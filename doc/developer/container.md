title: Container builds

The `Dockerfile` builds an Ubuntu 22.04 image with the system gfortran, gcc,
CMake, Ninja and ffmpeg, fpm 0.12.0, and Python with the packages of
`scripts/requirements-visual.txt` for the Matplotlib checks.

```bash
docker build -t fortplot .
docker run --rm -v $(pwd):/workspace fortplot make build
docker run --rm -v $(pwd):/workspace fortplot make test
docker run --rm -v $(pwd):/workspace fortplot make example
docker run --rm -it -v $(pwd):/workspace fortplot bash
```

The workflow `.github/workflows/container.yml` builds the image after each
push to `main` and publishes it to the GitHub Container Registry.
