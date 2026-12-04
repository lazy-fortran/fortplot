module fortplot
    !! Public interface of fortplot: the procedural plotting calls, the figure
    !! object `figure_t`, animation, colours and the real kind `wp`.
    !!
    !! ```fortran
    !! use fortplot
    !! call figure()
    !! call plot(x, y, label="data")
    !! call savefig("plot.png")
    !! ```
    !!
    !! `savefig` and `figure_t%savefig` write PNG, PDF, SVG or text, chosen by
    !! the file extension. Vega-Lite JSON comes from the separate `vl_*` and
    !! `spec_*` procedures, for example `spec_savefig`.

    use iso_fortran_env, only: wp => real64

    ! Core types and constants
    use fortplot_figure_core, only: figure_t
    use fortplot_datetime, only: datetime_t
    use fortplot_constants, only: EPSILON_COMPARE, EPSILON_GEOMETRY, &
                                  XLABEL_VERTICAL_OFFSET, YLABEL_HORIZONTAL_OFFSET, &
                                  TICK_MARK_LENGTH, TITLE_VERTICAL_OFFSET

    ! Animation functionality
    use fortplot_animation, only: animation_t, FuncAnimation, animation_callback_t

    ! Logging functionality
    use fortplot_logging, only: set_log_level, get_log_level, &
                                LOG_LEVEL_SILENT, LOG_LEVEL_ERROR, &
                                LOG_LEVEL_WARNING, LOG_LEVEL_INFO, LOG_LEVEL_DEBUG

    ! Validation functionality
    use fortplot_validation, only: validation_result_t, validate_file_exists, &
                                   validate_file_size, &
                                   validate_png_format, validate_pdf_format, &
                                   validate_ascii_format, &
                                   compare_with_baseline

    ! Color functionality
    use fortplot_colors, only: color_t, parse_color, parse_color_rgba, is_valid_color, &
                               validate_color_for_backend, clear_color_cache

    ! Contour extraction functionality
    use fortplot_contour_regions, only: contour_region_t, contour_polygon_t, &
                                        extract_contour_regions

    ! Annotation functionality with coordinate constants
    use fortplot_annotations, only: COORD_DATA, COORD_FIGURE, COORD_AXIS

    ! Vega-Lite spec types and builder API
    use fortplot_spec_types, only: spec_t, mark_t, encoding_t, channel_t, &
                                   data_t, data_column_t, scale_t, axis_t, &
                                   layer_t
    use fortplot_spec_builder, only: vl_line, vl_point, vl_bar, vl_area, &
                                     vl_layer_add, vl_channel, spec_savefig
    use fortplot_spec_frontend_adapters, only: figure_to_spec
    use fortplot_spec_json, only: spec_to_json, spec_to_json_file, &
                                   escape_json_string
    use fortplot_spec_json_parse, only: json_to_spec

    ! Matplotlib-compatible API (all pyplot-style functions)
    use fortplot_matplotlib, only: plot, contour, contour_filled, contourf, &
                                    pcolormesh, streamplot, quiver, add_quiver, &
                                    hist, histogram, scatter, errorbar, boxplot, &
                                    bar, barh, text, annotate, &
                                    imshow, pie, polar, step, stem, &
                                    fill, fill_between, twinx, twiny, colorbar, &
                                    xlabel, ylabel, title, suptitle, legend, grid, &
                                    savefig, savefig_with_status, figure, subplot, &
                                    subplots, subplots_grid, &
                                    add_plot, add_contour, add_contour_filled, &
                                    add_contourf, &
                                    add_pcolormesh, add_errorbar, &
                                    add_3d_plot, add_surface, add_parametric_surface, &
                                    add_scatter, &
                                    set_xscale, set_yscale, xscale, yscale, &
                                    xlim, ylim, view_init, &
                                    set_line_width, set_text_charset, &
                                    set_text_color_mode, set_ydata, use_axis, &
                                    get_active_axis, minorticks_on, axis, &
                                    tight_layout, &
                                    axhline, axvline, hlines, vlines, &
                                    set_xticks, set_yticks, &
                                    show, show_viewer, &
                                    ion, ioff, draw, pause, &
                                    ensure_global_figure_initialized, get_global_figure

    implicit none
    private

    ! =========================================================================
    ! PUBLIC INTERFACE RE-EXPORTS
    ! =========================================================================

    ! Core types and constants
    public :: figure_t, datetime_t, wp

    ! Numerical constants
    public :: EPSILON_COMPARE, EPSILON_GEOMETRY, &
              XLABEL_VERTICAL_OFFSET, YLABEL_HORIZONTAL_OFFSET, TICK_MARK_LENGTH, &
              TITLE_VERTICAL_OFFSET

    ! Coordinate system constants for annotations
    public :: COORD_DATA, COORD_FIGURE, COORD_AXIS

    ! Matplotlib-compatible plotting functions
    public :: plot, contour, contour_filled, contourf, pcolormesh
    public :: streamplot, quiver
    public :: add_quiver
    public :: hist, histogram, scatter, errorbar, boxplot
    public :: bar, barh
    public :: imshow, pie, polar, step, stem
    public :: fill, fill_between, twinx, twiny
    public :: colorbar
    public :: text, annotate
    public :: axhline, axvline, hlines, vlines

    ! Figure management and configuration
    public :: figure, subplot, subplots, subplots_grid
    public :: xlabel, ylabel, title, suptitle, legend, grid
    public :: xlim, ylim, view_init, set_xscale, set_yscale, xscale, yscale
    public :: set_line_width, set_text_charset, set_text_color_mode
    public :: set_ydata, use_axis, get_active_axis, minorticks_on, axis
    public :: tight_layout
    public :: set_xticks, set_yticks
    public :: savefig, savefig_with_status

    ! Extended plotting functions
    public :: add_plot, add_contour, add_contour_filled, add_contourf
    public :: add_pcolormesh
    public :: add_errorbar, add_3d_plot, add_surface, add_parametric_surface, &
              add_scatter

    ! Display functions
    public :: show, show_viewer
    public :: ion, ioff, draw, pause

    ! Global figure access
    public :: ensure_global_figure_initialized, get_global_figure

    ! Animation interface
    public :: animation_t, FuncAnimation, animation_callback_t

    ! Logging interface
    public :: set_log_level, get_log_level
    public :: LOG_LEVEL_SILENT, LOG_LEVEL_ERROR
    public :: LOG_LEVEL_WARNING, LOG_LEVEL_INFO, LOG_LEVEL_DEBUG

    ! Validation interface
    public :: validation_result_t
    public :: validate_file_exists, validate_file_size
    public :: validate_png_format, validate_pdf_format, validate_ascii_format
    public :: compare_with_baseline

    ! Color interface
    public :: color_t
    public :: parse_color, parse_color_rgba, is_valid_color
    public :: validate_color_for_backend, clear_color_cache

    ! Contour region extraction interface
    public :: contour_region_t, contour_polygon_t, extract_contour_regions

    ! Vega-Lite spec types
    public :: spec_t, mark_t, encoding_t, channel_t
    public :: data_t, data_column_t, scale_t, axis_t, layer_t

    ! Vega-Lite builder API
    public :: vl_line, vl_point, vl_bar, vl_area
    public :: vl_layer_add, vl_channel
    public :: spec_savefig, figure_to_spec
    public :: spec_to_json, spec_to_json_file, json_to_spec
    public :: escape_json_string

    ! =========================================================================
    ! STYLE CONSTANTS (matplotlib-compatible)
    ! =========================================================================

    character(len=*), parameter, public :: LINESTYLE_SOLID = '-'      !! solid line
    character(len=*), parameter, public :: LINESTYLE_DASHED = '--'    !! dashed line
    character(len=*), parameter, public :: LINESTYLE_DOTTED = ':'     !! dotted line
    character(len=*), parameter, public :: LINESTYLE_DASHDOT = '-.'   !! dash-dot line
    character(len=*), parameter, public :: LINESTYLE_NONE = 'None'    !! no line, markers only

    character(len=*), parameter, public :: MARKER_POINT = '.'          !! point
    character(len=*), parameter, public :: MARKER_CIRCLE = 'o'         !! circle
    character(len=*), parameter, public :: MARKER_CROSS = 'x'          !! diagonal cross
    character(len=*), parameter, public :: MARKER_SQUARE = 's'         !! square
    character(len=*), parameter, public :: MARKER_DIAMOND = 'D'        !! diamond
    character(len=*), parameter, public :: MARKER_PLUS = '+'           !! plus sign
    character(len=*), parameter, public :: MARKER_STAR = '*'           !! star
    character(len=*), parameter, public :: MARKER_TRIANGLE_UP = '^'    !! upward triangle
    character(len=*), parameter, public :: MARKER_TRIANGLE_DOWN = 'v'  !! downward triangle
    character(len=*), parameter, public :: MARKER_PENTAGON = 'p'       !! pentagon
    character(len=*), parameter, public :: MARKER_HEXAGON = 'h'        !! hexagon

end module fortplot
