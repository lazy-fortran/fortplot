#!/bin/sh
# Checks of the source tree and of the PDF axes that are not Fortran tests.
set -eu
cd "$(dirname "$0")/.."
python3 scripts/check_package_links.py
bash scripts/test_no_tracked_python_bytecode.sh
bash scripts/test_pcolormesh_guard.sh
python3 scripts/test_directory_organization_limits.py
python3 scripts/test_pdf_axes_color_black.py
