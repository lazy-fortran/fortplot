#!/bin/sh
# Fetches the sources of Matplotlib and pyplot-fortran for reference.
set -eu
cd "$(dirname "$0")"
[ -d matplotlib ] || {
    curl -fsSL https://github.com/matplotlib/matplotlib/archive/refs/tags/v3.10.3.tar.gz | tar xz
    mv matplotlib-3.10.3 matplotlib
}
[ -d pyplot-fortran ] || git clone -q --depth 1 https://github.com/jacobwilliams/pyplot-fortran.git
