title: Releases

## Version numbers

Versions are `YYYY.MM.PATCH`: release year, release month and a patch number
within the month, for example `2026.05.1`. A breaking change needs a new month
or year, and the changelog lists it under `### Breaking changes`.

The version in `fpm.toml` (`version`) and in `CMakeLists.txt`
(`project(... VERSION ...)`) must be equal.

## Steps

1. In `CHANGELOG.md`, rename `[Unreleased]` to `[X.Y.Z]` with the release
   date.
2. Set the new version in `fpm.toml` and `CMakeLists.txt`.
3. Run the checks:
   ```sh
   fpm build
   fo test
   bash scripts/verify_artifacts.sh
   bash scripts/run_examples.sh
   fo doc
   ```
4. Enable the repository on Zenodo if the release is to be archived there.
5. Commit, tag and push:
   ```sh
   git add CHANGELOG.md fpm.toml CMakeLists.txt
   git commit -m "release: vX.Y.Z"
   git tag -a vX.Y.Z -m "Version X.Y.Z"
   git push origin main --tags
   ```
6. Create a GitHub release from the tag with the changelog entry as notes.

Releases are tags on `main`. There are no release branches.

## Pinning a release

fpm:

```toml
[dependencies]
fortplot = { git = "https://github.com/lazy-fortran/fortplot", tag = "vYYYY.MM.PATCH" }
```

CMake:

```cmake
FetchContent_Declare(fortplot
    GIT_REPOSITORY https://github.com/lazy-fortran/fortplot
    GIT_TAG vYYYY.MM.PATCH)
```
