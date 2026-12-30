module fortplot_figure_core

    !! EXCEPTION: This module is 817 lines, exceeding the ~500-line soft limit.
    !! Fortran requires all `procedure ::` and `generic ::` type-bound procedure
    !! interfaces to be declared in the same module as the type definition. The
    !! ~175 lines of type definition + ~642 lines of explicit interface blocks
    !! cannot be split without a major architectural refactor (submodule interface
    !! modules or facade pattern). Implementations are already split across the
    !! submodules listed in the imports above. See issue #1925.

    use, intrinsic :: iso_fortran_env, only: wp => real64
    use fortplot_context
    use fortplot_annotations, only: text_annotation_t
    use fortplot_logging, only: log_error, log_warning
    ! Import refactored modules
    use fortplot_plot_data, only: plot_data_t, arrow_data_t, subplot_data_t, &
                                  PLOT_TYPE_LINE, PLOT_TYPE_CONTOUR, &
                                  PLOT_TYPE_PCOLORMESH, PLOT_TYPE_BOXPLOT, &
                                  PLOT_TYPE_SCATTER, PLOT_TYPE_FILL, &
                                  PLOT_TYPE_SURFACE, PLOT_TYPE_POLAR, &
                                  AXIS_PRIMARY, AXIS_TWINX, AXIS_TWINY
    use fortplot_figure_initialization, only: figure_state_t, ensure_figure_storage
    use fortplot_figure_plot_management, only: next_plot_color, next_patch_color
    use fortplot_figure_reflines, only: core_axhline, core_axvline, &
                                        core_hlines, core_vlines
    use fortplot_string_utils, only: to_lowercase
    use fortplot_datetime, only: datetime_t, datetime_to_unix_seconds
    ! Core procedure modules (provide explicit interfaces for submodules)
    use fortplot_figure_core_config, only: core_grid, core_set_xlabel, core_set_ylabel, &
                                            core_set_title, core_set_xscale, core_set_yscale, &
                                            core_set_xlim, core_set_ylim, core_set_line_width, &
                                            core_set_view, core_set_text_charset, &
                                            core_set_text_color_mode, &
                                            core_set_xaxis_date_format, core_set_yaxis_date_format
    use fortplot_figure_core_utils, only: core_set_ydata, core_figure_legend
    use fortplot_figure_core_accessors, only: core_get_width, core_get_height, &
                                               core_get_rendered, core_set_rendered, &
                                               core_get_plot_count, core_get_plots, &
                                               core_get_x_min, core_get_x_max, &
                                               core_get_y_min, core_get_y_max, &
                                               core_backend_color, core_backend_associated, &
                                               core_backend_line, core_backend_arrow, &
                                               core_setup_png_backend_for_animation, &
                                               core_extract_rgb_data_for_animation, &
                                               core_extract_png_data_for_animation
    use fortplot_figure_core_operations, only: core_initialize, core_add_plot, core_add_contour, &
                                                core_add_contour_filled, core_add_surface, &
                                                core_add_pcolormesh, core_add_fill_between, &
                                                core_add_pie, core_streamplot, core_quiver, &
                                                core_savefig, core_savefig_with_status, core_show
    use fortplot_figure_core_advanced, only: core_scatter, core_hist, core_boxplot, core_colorbar
    use fortplot_matplotlib_color_utils, only: resolve_color_string_or_rgb
    use fortplot_figure_management, only: core_clear, core_clear_streamlines, core_destroy, &
                                           figure_subplots, figure_subplot_plot, &
                                           figure_subplot_plot_count, figure_subplot_set_title, &
                                           figure_subplot_set_xlabel, figure_subplot_set_ylabel, &
                                           figure_subplot_title, figure_savefig_with_status, &
                                           figure_show
    implicit none

    private
    public :: figure_t, plot_data_t, subplot_data_t
    public :: PLOT_TYPE_LINE, PLOT_TYPE_CONTOUR, PLOT_TYPE_PCOLORMESH, &
              PLOT_TYPE_BOXPLOT, PLOT_TYPE_SCATTER, PLOT_TYPE_FILL, &
              PLOT_TYPE_SURFACE, PLOT_TYPE_POLAR

    !! CORE TYPE DEFINITION
    type :: figure_t
        !! Main figure class implementing Facade Pattern for plotting operations
        !!
        !! This type provides a unified interface for all figure operations while
        !! delegating implementation details to specialized modules. The design
        !! follows object-oriented principles with clear separation of concerns.
        type(figure_state_t) :: state

        type(plot_data_t), allocatable :: plots(:)
        type(plot_data_t), allocatable :: streamlines(:)
        type(text_annotation_t), allocatable :: annotations(:)
        integer :: annotation_count = 0
        integer :: max_annotations = 1000
        integer :: subplot_rows = 0
        integer :: subplot_cols = 0
        integer :: current_subplot = 1
        type(subplot_data_t), allocatable :: subplots_array(:, :)
        character(len=:), allocatable :: title
        character(len=:), allocatable :: xlabel
        character(len=:), allocatable :: ylabel
        integer :: plot_count = 0

    contains
        procedure :: initialize
        procedure, public :: add_plot_real
        procedure, public :: add_plot_datetime
        generic :: add_plot => add_plot_real, add_plot_datetime
        generic :: plot => add_plot_real, add_plot_datetime
        procedure :: add_contour
        procedure :: add_contour_filled
        procedure :: add_contourf
        procedure :: add_surface
        procedure :: add_pcolormesh
        procedure :: streamplot
        procedure :: quiver
        procedure :: savefig
        procedure :: save => savefig
        procedure :: savefig_with_status
        procedure :: svg_text
        procedure :: set_xlabel
        procedure :: set_ylabel
        procedure :: set_title
        procedure :: set_xscale
        procedure :: set_yscale
        procedure :: set_text_charset
        procedure :: set_text_color_mode
        procedure :: set_xaxis_date_format
        procedure :: set_yaxis_date_format
        procedure :: set_xlim
        procedure :: set_ylim
        procedure :: set_view
        procedure :: view_init => set_view
        procedure :: set_line_width
        procedure :: set_ydata
        procedure :: legend => figure_legend
        procedure :: colorbar
        procedure :: show
        procedure :: clear
        procedure :: clear_streamlines
        procedure :: grid
        procedure :: add_hist
        procedure :: hist => add_hist
        procedure :: boxplot
        procedure :: scatter
        procedure :: add_imshow
        procedure :: add_pie
        procedure :: add_polar
        procedure :: add_step
        procedure :: add_stem
        procedure :: add_fill
        procedure :: add_fill_between
        procedure :: twinx
        procedure :: twiny
        procedure :: use_axis
        procedure :: get_active_axis
        ! Subplot methods
        procedure :: subplots
        procedure :: suptitle
        procedure :: subplot_plot
        procedure :: subplot_bar
        procedure :: subplot_barh
        procedure :: subplot_hist
        procedure :: subplot_boxplot
        procedure :: subplot_scatter
        procedure :: relocate_last_plot_to_subplot
        procedure :: subplot_plot_count
        procedure :: subplot_set_title
        procedure :: subplot_set_xlabel
        procedure :: subplot_set_ylabel
        procedure :: subplot_title
        procedure :: get_width
        procedure :: get_height
        procedure :: get_rendered
        procedure :: set_rendered
        procedure :: get_plot_count
        procedure :: get_plots
        procedure :: setup_png_backend_for_animation
        procedure :: extract_rgb_data_for_animation
        procedure :: extract_png_data_for_animation
        procedure :: backend_color
        procedure :: backend_line
        procedure :: backend_arrow
        procedure :: clear_backend_arrows
        procedure :: backend_associated
        procedure :: get_x_min
        procedure :: get_x_max
        procedure :: get_y_min
        procedure :: get_y_max
        procedure :: get_dpi
        procedure :: set_dpi
        procedure :: axhline
        procedure :: axvline
        procedure :: hlines
        procedure :: vlines
        procedure :: set_minor_ticks
        procedure :: set_minor_tick_count
        procedure :: minorticks_on
        procedure :: set_xticks
        procedure :: set_yticks
        procedure :: set_xtick_labels
        procedure :: set_ytick_labels
        procedure, private :: set_aspect_str
        procedure, private :: set_aspect_num
        generic :: set_aspect => set_aspect_str, set_aspect_num
        procedure :: tight_layout
        final :: destroy
    end type figure_t

    interface
        module subroutine set_xticks(self, positions, labels)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: positions(:)
            character(len=*), intent(in), optional :: labels(:)
        end subroutine set_xticks

        module subroutine set_yticks(self, positions, labels)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: positions(:)
            character(len=*), intent(in), optional :: labels(:)
        end subroutine set_yticks

        module subroutine set_xtick_labels(self, labels)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: labels(:)
        end subroutine set_xtick_labels

        module subroutine set_ytick_labels(self, labels)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: labels(:)
        end subroutine set_ytick_labels
    end interface

    interface
        module subroutine add_imshow(self, z, xlim, ylim, cmap, alpha, vmin, vmax, &
                                     origin, extent, interpolation, aspect)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: z(:, :)
            real(wp), intent(in), optional :: xlim(2), ylim(2)
            character(len=*), intent(in), optional :: cmap, origin
            character(len=*), intent(in), optional :: interpolation, aspect
            real(wp), intent(in), optional :: alpha, vmin, vmax
            real(wp), intent(in), optional :: extent(4)
        end subroutine add_imshow

        module subroutine add_polar(self, theta, r, label, fmt, linestyle, marker, &
                                    color)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: theta(:), r(:)
            character(len=*), intent(in), optional :: label, fmt
            character(len=*), intent(in), optional :: linestyle, marker, color
        end subroutine add_polar

        module subroutine add_step(self, x, y, label, where, linestyle, color, &
                                   linewidth)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:)
            character(len=*), intent(in), optional :: label, where
            character(len=*), intent(in), optional :: linestyle, color
            real(wp), intent(in), optional :: linewidth
        end subroutine add_step

        module subroutine add_stem(self, x, y, label, linefmt, markerfmt, basefmt, &
                                   bottom)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:)
            character(len=*), intent(in), optional :: label, linefmt
            character(len=*), intent(in), optional :: markerfmt, basefmt
            real(wp), intent(in), optional :: bottom
        end subroutine add_stem

        module subroutine add_fill(self, x, y, color, alpha)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:)
            character(len=*), intent(in), optional :: color
            real(wp), intent(in), optional :: alpha
        end subroutine add_fill

       module subroutine add_fill_between(self, x, y1, y2, where, color, alpha, &
                                            interpolate)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y1(:)
            real(wp), intent(in), optional :: y2(:)
            logical, intent(in), optional :: where (:)
            character(len=*), intent(in), optional :: color
            real(wp), intent(in), optional :: alpha
            logical, intent(in), optional :: interpolate
        end subroutine add_fill_between

        module subroutine add_pie(self, values, labels, autopct, startangle, colors, &
                                  explode)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: values(:)
            character(len=*), intent(in), optional :: labels(:)
            character(len=*), intent(in), optional :: autopct
            real(wp), intent(in), optional :: startangle
            character(len=*), intent(in), optional :: colors(:)
            real(wp), intent(in), optional :: explode(:)
        end subroutine add_pie

        module subroutine add_pie_annotations(self, pie_plot)
            class(figure_t), intent(inout) :: self
            type(plot_data_t), intent(in) :: pie_plot
        end subroutine add_pie_annotations

        module subroutine store_pie_autopct_texts(pie_plot)
            type(plot_data_t), intent(inout) :: pie_plot
        end subroutine store_pie_autopct_texts

        module subroutine add_ascii_pie_entries(backend, pie_plot)
            use fortplot_ascii, only: ascii_context
            class(ascii_context), intent(inout) :: backend
            type(plot_data_t), intent(in) :: pie_plot
        end subroutine add_ascii_pie_entries

        module subroutine add_autopct_annotations(self, pie_plot)
            class(figure_t), intent(inout) :: self
            type(plot_data_t), intent(in) :: pie_plot
        end subroutine add_autopct_annotations

        module subroutine add_label_annotations(self, pie_plot)
            class(figure_t), intent(inout) :: self
            type(plot_data_t), intent(in) :: pie_plot
        end subroutine add_label_annotations

        module subroutine append_figure_annotation(self, x, y, text, ha_value, va_value)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: x, y
            character(len=*), intent(in) :: text
            character(len=*), intent(in) :: ha_value, va_value
        end subroutine append_figure_annotation

        module subroutine format_autopct_value(value, total_value, fmt, text, warned)
            real(wp), intent(in) :: value, total_value
            character(len=*), intent(in) :: fmt
            character(len=:), allocatable, intent(out) :: text
            logical, intent(inout) :: warned
        end subroutine format_autopct_value

        module subroutine parse_autopct_spec(fmt, start_pos, spec_end, width, &
                                             precision, plus_flag, space_flag, &
                                             left_flag, zero_flag, ok)
            character(len=*), intent(in) :: fmt
            integer, intent(in) :: start_pos
            integer, intent(out) :: spec_end
            integer, intent(out) :: width, precision
            logical, intent(out) :: plus_flag, space_flag, left_flag, zero_flag
            logical, intent(out) :: ok
        end subroutine parse_autopct_spec

        module subroutine build_autopct_chunk(percent, width, precision, plus_flag, &
                                              space_flag, left_flag, zero_flag, chunk)
            real(wp), intent(in) :: percent
            integer, intent(in) :: width, precision
            logical, intent(in) :: plus_flag, space_flag, left_flag, zero_flag
            character(len=:), allocatable, intent(out) :: chunk
        end subroutine build_autopct_chunk

        pure module function determine_alignment(angle) result(alignment)
            real(wp), intent(in) :: angle
            character(len=8) :: alignment
        end function determine_alignment
    end interface

    interface
        module subroutine add_plot_datetime(self, x, y, label, linestyle, color, alpha)
            class(figure_t), intent(inout) :: self
            type(datetime_t), intent(in) :: x(:)
            real(wp), contiguous, intent(in) :: y(:)
            character(len=*), intent(in), optional :: label, linestyle
            real(wp), intent(in), optional :: color(3)
            real(wp), intent(in), optional :: alpha
        end subroutine add_plot_datetime

        module subroutine savefig(self, filename, blocking)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: filename
            logical, intent(in), optional :: blocking
        end subroutine savefig

        module subroutine savefig_with_status(self, filename, status, blocking)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: filename
            integer, intent(out) :: status
            logical, intent(in), optional :: blocking
        end subroutine savefig_with_status

        module subroutine svg_text(self, text, room)
            !! The figure as an `<svg>` element for a web page: without a
            !! background, in the text colour of the page. `room` is the space
            !! left of, right of, above and below the axes in pixels, for a
            !! figure without subplots.
            class(figure_t), intent(inout) :: self
            character(len=:), allocatable, intent(out) :: text
            integer, intent(in), optional :: room(4)
        end subroutine svg_text

        module subroutine show(self, blocking)
            class(figure_t), intent(inout) :: self
            logical, intent(in), optional :: blocking
        end subroutine show

        module subroutine set_xaxis_date_format(self, format)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: format
        end subroutine set_xaxis_date_format

        module subroutine set_yaxis_date_format(self, format)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: format
        end subroutine set_yaxis_date_format
    end interface


    interface
        module subroutine initialize(self, width, height, backend, dpi)
            class(figure_t), intent(inout) :: self
            integer, intent(in), optional :: width, height
            character(len=*), intent(in), optional :: backend
            real(wp), intent(in), optional :: dpi
        end subroutine initialize

        module subroutine add_plot_real(self, x, y, label, linestyle, color, alpha)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:)
            character(len=*), intent(in), optional :: label, linestyle
            real(wp), intent(in), optional :: color(3)
            real(wp), intent(in), optional :: alpha
        end subroutine add_plot_real

        module subroutine colorbar(self, plot_index, label, location, fraction, pad, &
                                  shrink, ticks, ticklabels, label_fontsize)
            class(figure_t), intent(inout) :: self
            integer, intent(in), optional :: plot_index
            character(len=*), intent(in), optional :: label, location
            real(wp), intent(in), optional :: fraction, pad, shrink
            real(wp), intent(in), optional :: ticks(:)
            character(len=*), intent(in), optional :: ticklabels(:)
            real(wp), intent(in), optional :: label_fontsize
        end subroutine colorbar

        module subroutine add_contour(self, x_grid, y_grid, z_grid, levels, label)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x_grid(:), y_grid(:), z_grid(:, :)
            real(wp), intent(in), optional :: levels(:)
            character(len=*), intent(in), optional :: label
        end subroutine add_contour

module subroutine add_contour_filled(self, x_grid, y_grid, z_grid, levels, &
                                             cmap, show_colorbar, label, colormap)
            !! Add a filled contour plot to the figure
            !!
            !! `cmap` is the matplotlib-canonical keyword; `colormap` is a
            !! backward-compatible alias.
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x_grid(:), y_grid(:), z_grid(:, :)
            real(wp), intent(in), optional :: levels(:)
            character(len=*), intent(in), optional :: cmap, label, colormap
            logical, intent(in), optional :: show_colorbar
        end subroutine add_contour_filled

        module subroutine add_contourf(self, x_grid, y_grid, z_grid, levels, &
                                       cmap, show_colorbar, label, colormap)
            !! Add a filled contour plot to the figure
            !!
            !! Matplotlib-canonical alias for add_contour_filled.
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x_grid(:), y_grid(:), z_grid(:, :)
            real(wp), intent(in), optional :: levels(:)
            character(len=*), intent(in), optional :: cmap, label, colormap
            logical, intent(in), optional :: show_colorbar
        end subroutine add_contourf

        module subroutine add_surface(self, x_grid, y_grid, z_grid, label, cmap, &
                                      show_colorbar, alpha, edgecolor, linewidth, &
                                      filled, colormap)
            !! Add a 3D surface plot to the figure
            !!
            !! `cmap` is the matplotlib-canonical keyword; `colormap` is a
            !! backward-compatible alias.
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x_grid(:), y_grid(:), z_grid(:, :)
            character(len=*), intent(in), optional :: label, cmap, colormap
            logical, intent(in), optional :: show_colorbar, filled
            real(wp), intent(in), optional :: alpha, linewidth
            real(wp), intent(in), optional :: edgecolor(3)
        end subroutine add_surface

        module subroutine add_pcolormesh(self, x, y, c, cmap, vmin, vmax, &
                                         edgecolors, linewidths, colormap, shading)
            !! Add a pcolormesh plot to the figure
            !!
            !! `cmap` is the matplotlib-canonical keyword; `colormap` is a
            !! backward-compatible alias.
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:), c(:, :)
            character(len=*), intent(in), optional :: shading, cmap, colormap
            real(wp), intent(in), optional :: vmin, vmax
            real(wp), intent(in), optional :: edgecolors(3)
            real(wp), intent(in), optional :: linewidths
        end subroutine add_pcolormesh

        module subroutine streamplot(self, x, y, u, v, density, color, linewidth, &
                                    rtol, atol, max_time, arrowsize, arrowstyle)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:), u(:, :), v(:, :)
            real(wp), intent(in), optional :: density
            real(wp), intent(in), optional :: color(3)
            real(wp), intent(in), optional :: linewidth
            real(wp), intent(in), optional :: rtol, atol, max_time
            real(wp), intent(in), optional :: arrowsize
            character(len=*), intent(in), optional :: arrowstyle
        end subroutine streamplot

        module subroutine quiver(self, x, y, u, v, scale, color, width, headwidth, &
                                headlength, units, pivot, scale_units, angles, colormap, &
                                alpha)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:), u(:), v(:)
            real(wp), intent(in), optional :: scale
            real(wp), intent(in), optional :: color(3)
            real(wp), intent(in), optional :: width, headwidth, headlength
            character(len=*), intent(in), optional :: units, pivot, scale_units, angles
            character(len=*), intent(in), optional :: colormap
            real(wp), intent(in), optional :: alpha
        end subroutine quiver

        module subroutine grid(self, enabled, which, axis, alpha, linestyle)
            class(figure_t), intent(inout) :: self
            logical, intent(in), optional :: enabled
            character(len=*), intent(in), optional :: which, axis, linestyle
            real(wp), intent(in), optional :: alpha
        end subroutine grid

        module subroutine add_hist(self, data, bins, density, label, color, &
                                   range, weights, cumulative, orientation, alpha)
            !! Add a histogram plot (matplotlib-compatible).
            !!
            !! `color` accepts a named color string (e.g. 'red', '#ff0000')
            !! or an RGB triple formatted as three space-separated values
            !! between 0 and 1 (e.g. '0.5 0.2 0.8').  When omitted the
            !! default palette colour is used.
            !!
            !! Alias: `hist` is bound to this procedure.
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: data(:)
            integer, intent(in), optional :: bins
            logical, intent(in), optional :: density
            character(len=*), intent(in), optional :: label
            character(len=*), intent(in), optional :: color
            real(wp), intent(in), optional :: range(2)
            real(wp), intent(in), optional :: weights(:)
            logical, intent(in), optional :: cumulative
            character(len=*), intent(in), optional :: orientation
            real(wp), intent(in), optional :: alpha
        end subroutine add_hist

       module subroutine boxplot(self, data, position, width, label, show_outliers, &
                                  horizontal, color)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: data(:)
            real(wp), intent(in), optional :: position
            real(wp), intent(in), optional :: width
            character(len=*), intent(in), optional :: label
            logical, intent(in), optional :: show_outliers
            logical, intent(in), optional :: horizontal
            real(wp), intent(in), optional :: color(3)
        end subroutine boxplot

        module subroutine set_xlabel(self, label)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: label
        end subroutine set_xlabel

        module subroutine set_ylabel(self, label)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: label
        end subroutine set_ylabel

        module subroutine set_title(self, title)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: title
        end subroutine set_title

        module subroutine set_text_charset(self, charset)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: charset
        end subroutine set_text_charset

        module subroutine set_text_color_mode(self, mode)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: mode
        end subroutine set_text_color_mode

        module subroutine set_xscale(self, scale, threshold, base, linscale)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: scale
            real(wp), intent(in), optional :: threshold, base, linscale
        end subroutine set_xscale

        module subroutine set_yscale(self, scale, threshold, base, linscale)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: scale
            real(wp), intent(in), optional :: threshold, base, linscale
        end subroutine set_yscale

        module subroutine set_xlim(self, x_min, x_max)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: x_min, x_max
        end subroutine set_xlim

        module subroutine set_ylim(self, y_min, y_max)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: y_min, y_max
        end subroutine set_ylim

        module subroutine set_view(self, elev, azim, dist)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in), optional :: elev, azim, dist
        end subroutine set_view

        module subroutine set_line_width(self, width)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: width
        end subroutine set_line_width

        module subroutine set_ydata(self, plot_index, y_new)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: plot_index
            real(wp), contiguous, intent(in) :: y_new(:)
        end subroutine set_ydata

        module subroutine figure_legend(self, location)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in), optional :: location
        end subroutine figure_legend

        module subroutine clear(self)
            class(figure_t), intent(inout) :: self
        end subroutine clear

        module subroutine clear_streamlines(self)
            class(figure_t), intent(inout) :: self
        end subroutine clear_streamlines

        module subroutine destroy(self)
            type(figure_t), intent(inout) :: self
        end subroutine destroy

        module function get_width(self) result(width)
            class(figure_t), intent(in) :: self
            integer :: width
        end function get_width

        module function get_height(self) result(height)
            class(figure_t), intent(in) :: self
            integer :: height
        end function get_height

        module function get_rendered(self) result(rendered)
            class(figure_t), intent(in) :: self
            logical :: rendered
        end function get_rendered

        module subroutine set_rendered(self, rendered)
            class(figure_t), intent(inout) :: self
            logical, intent(in) :: rendered
        end subroutine set_rendered

        module function get_plot_count(self) result(plot_count)
            class(figure_t), intent(in) :: self
            integer :: plot_count
        end function get_plot_count

        module function get_plots(self) result(plots_ptr)
            class(figure_t), intent(in), target :: self
            type(plot_data_t), pointer :: plots_ptr(:)
        end function get_plots

        module subroutine setup_png_backend_for_animation(self)
            class(figure_t), intent(inout) :: self
        end subroutine setup_png_backend_for_animation

        module subroutine extract_rgb_data_for_animation(self, rgb_data)
            class(figure_t), intent(inout) :: self
            real(wp), intent(out) :: rgb_data(:, :, :)
        end subroutine extract_rgb_data_for_animation

        module subroutine extract_png_data_for_animation(self, png_data, status)
            class(figure_t), intent(inout) :: self
            integer(1), allocatable, intent(out) :: png_data(:)
            integer, intent(out) :: status
        end subroutine extract_png_data_for_animation

        module subroutine backend_color(self, r, g, b)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: r, g, b
        end subroutine backend_color

        module function backend_associated(self) result(is_associated)
            class(figure_t), intent(in) :: self
            logical :: is_associated
        end function backend_associated

        module subroutine backend_line(self, x1, y1, x2, y2)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: x1, y1, x2, y2
        end subroutine backend_line

        module subroutine backend_arrow(self, x, y, dx, dy, size, style)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: x, y, dx, dy, size
            character(len=*), intent(in) :: style
        end subroutine backend_arrow

        module subroutine clear_backend_arrows(self)
            class(figure_t), intent(inout) :: self
        end subroutine clear_backend_arrows

        module function get_x_min(self) result(x_min)
            class(figure_t), intent(in) :: self
            real(wp) :: x_min
        end function get_x_min

        module function get_x_max(self) result(x_max)
            class(figure_t), intent(in) :: self
            real(wp) :: x_max
        end function get_x_max

        module function get_y_min(self) result(y_min)
            class(figure_t), intent(in) :: self
            real(wp) :: y_min
        end function get_y_min

        module function get_y_max(self) result(y_max)
            class(figure_t), intent(in) :: self
            real(wp) :: y_max
        end function get_y_max

        module function get_dpi(self) result(dpi)
            class(figure_t), intent(in) :: self
            real(wp) :: dpi
        end function get_dpi

        module subroutine set_dpi(self, dpi)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: dpi
        end subroutine set_dpi

        module subroutine scatter(self, x, y, s, c, marker, markersize, color, &
                                 colormap, alpha, edgecolor, facecolor, linewidth, &
                                 vmin, vmax, label, show_colorbar)
            !! Scatter with deferred-shape `s(..)` to accept scalar or array.
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:), y(:)
            real(wp), intent(in), optional :: s(..), c(:)
            character(len=*), intent(in), optional :: marker, colormap, label
            real(wp), intent(in), optional :: markersize, alpha, linewidth, vmin, &
                                             vmax
            real(wp), intent(in), optional :: color(3), edgecolor(3), facecolor(3)
            logical, intent(in), optional :: show_colorbar
        end subroutine scatter

        module subroutine twinx(self)
            class(figure_t), intent(inout) :: self
        end subroutine twinx

        module subroutine twiny(self)
            class(figure_t), intent(inout) :: self
        end subroutine twiny

        module subroutine use_axis(self, axis_name)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: axis_name
        end subroutine use_axis

        module function get_active_axis(self) result(axis_name)
            class(figure_t), intent(in) :: self
            character(len=10) :: axis_name
        end function get_active_axis

        module subroutine subplots(self, nrows, ncols)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: nrows, ncols
        end subroutine subplots

        module subroutine suptitle(self, title_text, fontsize)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: title_text
            real(wp), intent(in), optional :: fontsize
        end subroutine suptitle

        module subroutine subplot_plot(self, row, col, x, y, label, linestyle, &
                                      marker, color, alpha)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            real(wp), contiguous, intent(in) :: x(:), y(:)
            character(len=*), intent(in), optional :: label, linestyle, marker
            real(wp), intent(in), optional :: color(3)
            real(wp), intent(in), optional :: alpha
        end subroutine subplot_plot

        module subroutine subplot_bar(self, row, col, x, heights, width, bottom, &
                                      label, color, edgecolor, align, alpha)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            real(wp), contiguous, intent(in) :: x(:), heights(:)
            real(wp), intent(in), optional :: width
            real(wp), intent(in), optional :: bottom(:)
            character(len=*), intent(in), optional :: label, align
            real(wp), intent(in), optional :: color(3), edgecolor(3), alpha
        end subroutine subplot_bar

        module subroutine subplot_barh(self, row, col, y, widths, height, left, &
                                       label, color, edgecolor, align, alpha)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            real(wp), contiguous, intent(in) :: y(:), widths(:)
            real(wp), intent(in), optional :: height
            real(wp), intent(in), optional :: left(:)
            character(len=*), intent(in), optional :: label, align
            real(wp), intent(in), optional :: color(3), edgecolor(3), alpha
        end subroutine subplot_barh

        module subroutine subplot_hist(self, row, col, data, bins, density, label, &
                                      color, range, weights, cumulative, &
                                      orientation, alpha)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            real(wp), contiguous, intent(in) :: data(:)
            integer, intent(in), optional :: bins
            logical, intent(in), optional :: density
            character(len=*), intent(in), optional :: label
            character(len=*), intent(in), optional :: color
            real(wp), intent(in), optional :: range(2)
            real(wp), intent(in), optional :: weights(:)
            logical, intent(in), optional :: cumulative
            character(len=*), intent(in), optional :: orientation
            real(wp), intent(in), optional :: alpha
        end subroutine subplot_hist

        module subroutine subplot_boxplot(self, row, col, data, position, width, &
                                          label, show_outliers, horizontal, color)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            real(wp), contiguous, intent(in) :: data(:)
            real(wp), intent(in), optional :: position
            real(wp), intent(in), optional :: width
            character(len=*), intent(in), optional :: label
            logical, intent(in), optional :: show_outliers
            logical, intent(in), optional :: horizontal
            real(wp), intent(in), optional :: color(3)
        end subroutine subplot_boxplot

        module subroutine subplot_scatter(self, row, col, x, y, s, c, marker, &
                                          markersize, color, colormap, alpha, &
                                          edgecolor, facecolor, linewidth, vmin, &
                                          vmax, label, show_colorbar)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            real(wp), contiguous, intent(in) :: x(:), y(:)
            real(wp), intent(in), optional :: s(..), c(:)
            character(len=*), intent(in), optional :: marker, colormap, label
            real(wp), intent(in), optional :: markersize, alpha, linewidth, vmin, &
                                             vmax
            real(wp), intent(in), optional :: color(3), edgecolor(3), facecolor(3)
            logical, intent(in), optional :: show_colorbar
        end subroutine subplot_scatter

        module subroutine relocate_last_plot_to_subplot(self)
            class(figure_t), intent(inout) :: self
        end subroutine relocate_last_plot_to_subplot

        module function subplot_plot_count(self, row, col) result(count)
            class(figure_t), intent(in) :: self
            integer, intent(in) :: row, col
            integer :: count
        end function subplot_plot_count

        module subroutine subplot_set_title(self, row, col, title)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            character(len=*), intent(in) :: title
        end subroutine subplot_set_title

        module subroutine subplot_set_xlabel(self, row, col, xlabel)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            character(len=*), intent(in) :: xlabel
        end subroutine subplot_set_xlabel

        module subroutine subplot_set_ylabel(self, row, col, ylabel)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: row, col
            character(len=*), intent(in) :: ylabel
        end subroutine subplot_set_ylabel

        module function subplot_title(self, row, col) result(title)
            class(figure_t), intent(in) :: self
            integer, intent(in) :: row, col
            character(len=:), allocatable :: title
        end function subplot_title

        module subroutine axhline(self, y, xmin, xmax, color, linestyle, linewidth, &
                                 label)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: y
            real(wp), intent(in), optional :: xmin, xmax
            character(len=*), intent(in), optional :: color, linestyle, label
            real(wp), intent(in), optional :: linewidth
        end subroutine axhline

        module subroutine axvline(self, x, ymin, ymax, color, linestyle, linewidth, &
                                 label)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: x
            real(wp), intent(in), optional :: ymin, ymax
            character(len=*), intent(in), optional :: color, linestyle, label
            real(wp), intent(in), optional :: linewidth
        end subroutine axvline

        module subroutine hlines(self, y, xmin, xmax, colors, linestyles, linewidth, &
                                label)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: y(:)
            real(wp), intent(in) :: xmin, xmax
            character(len=*), intent(in), optional :: colors, linestyles, label
            real(wp), intent(in), optional :: linewidth
        end subroutine hlines

        module subroutine vlines(self, x, ymin, ymax, colors, linestyles, linewidth, &
                                label)
            class(figure_t), intent(inout) :: self
            real(wp), contiguous, intent(in) :: x(:)
            real(wp), intent(in) :: ymin, ymax
            character(len=*), intent(in), optional :: colors, linestyles, label
            real(wp), intent(in), optional :: linewidth
        end subroutine vlines

        module subroutine set_minor_ticks(self, x, y)
            class(figure_t), intent(inout) :: self
            logical, intent(in), optional :: x, y
        end subroutine set_minor_ticks

        module subroutine set_minor_tick_count(self, count)
            class(figure_t), intent(inout) :: self
            integer, intent(in) :: count
        end subroutine set_minor_tick_count

        module subroutine minorticks_on(self)
            class(figure_t), intent(inout) :: self
        end subroutine minorticks_on

        module subroutine set_aspect_str(self, aspect)
            class(figure_t), intent(inout) :: self
            character(len=*), intent(in) :: aspect
        end subroutine set_aspect_str

        module subroutine set_aspect_num(self, ratio)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in) :: ratio
        end subroutine set_aspect_num

        module subroutine tight_layout(self, pad, w_pad, h_pad)
            class(figure_t), intent(inout) :: self
            real(wp), intent(in), optional :: pad, w_pad, h_pad
        end subroutine tight_layout
    end interface
end module fortplot_figure_core
