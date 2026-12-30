#!/bin/sh
# Compares fortplot with Matplotlib, which is needed only here.
#   verify_matplotlib.sh primitives   markers, text, ticks, legends and others by themselves
#   verify_matplotlib.sh parity       whole figures
set -eu
cd "$(dirname "$0")/.."

primitives() {
    python3 scripts/test_compare_matplotlib.py
    python3 scripts/test_verify_legend_parity.py
    python3 scripts/test_verify_contour_line_colorbar.py
    for name in test_marker_profile test_errorbar_geometry test_mathtext_layout_rendering \
        test_pdf_axes_matplotlib_defaults test_pdf_minor_ticks_matplotlib test_pdf_dpi_parity \
        test_spec_autosize_canvas test_spec_point_shapes test_spec_line_style \
        test_pcolormesh_cell_geometry test_legend_matplotlib test_quiver_mixed_axes \
        test_contour_line_contract test_colorbar_location_contract; do
        fpm test --flag -Warray-temporaries --target "$name"
    done
    artifacts=build/test/output/fortplot_test_
    output=output/visual-audit
    python3 scripts/verify_marker_parity.py --artifacts ${artifacts}marker_profile --output $output/markers
    python3 scripts/verify_errorbar_parity.py --artifacts ${artifacts}errorbar_geometry --output $output/errorbars
    python3 scripts/verify_mathtext_oracle.py
    python3 scripts/verify_spec_marker_oracle.py
    python3 scripts/verify_spec_line_style.py
    python3 scripts/verify_pcolormesh_parity.py --artifacts ${artifacts}pcolormesh_cell_geometry --output $output/pcolormesh
    python3 scripts/verify_legend_parity.py
    python3 scripts/verify_quiver_mixed_axes.py
    python3 scripts/verify_contour_line_colorbar.py
    python3 scripts/verify_colorbar_locations.py
    python3 scripts/test_verify_colorbar_locations.py
}

parity() {
    output=output/visual-audit/parity
    mkdir -p $output/reference $output/actual
    python3 scripts/ref_matplotlib.py $output/reference
    fpm run --target mpl_parity -- $output/actual
    python3 scripts/compare_matplotlib.py --reference $output/reference --actual $output/actual --output $output/comparison
}

case ${1:-} in
primitives | parity) "$1" ;;
*) echo "usage: $0 primitives|parity" >&2; exit 2 ;;
esac
