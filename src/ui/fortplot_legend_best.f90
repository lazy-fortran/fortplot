module fortplot_legend_best
    !! Resolve matplotlib 'best' legend placement against the plotted artists.
    !!
    !! Single Responsibility: collect artist sample points in data coordinates
    !! and delegate anchored-position selection to fortplot_legend_layout. Kept separate
    !! from rendering so the layout module stays free of plot_data_t.

    use, intrinsic :: iso_fortran_env, only: wp => real64
    use fortplot_plot_data, only: plot_data_t, PLOT_TYPE_BAR, PLOT_TYPE_HISTOGRAM, &
                                  PLOT_TYPE_BOXPLOT, PLOT_TYPE_PIE, PLOT_TYPE_SCATTER
    use fortplot_legend_layout, only: choose_best_legend_position
    use fortplot_legend_state, only: legend_t, LEGEND_BEST
    use fortplot_scales, only: apply_scale_transform
    implicit none

    private
    public :: resolve_best_legend_position

    real(wp), parameter :: DEFAULT_BAR_WIDTH = 0.8_wp

contains

    subroutine resolve_best_legend_position(legend, plots, plot_count, &
                                            x_min, x_max, y_min, y_max, &
                                            pixel_plot_width, pixel_plot_height, &
                                            xscale, yscale, symlog_threshold, &
                                            symlog_base, symlog_linscale)
        !! If the legend is in 'best' mode, pick the lowest-overlap position and
        !! retain automatic mode for subsequent renders. Coordinates are relative to
        !! the data window origin (x_min, y_min), matching the layout module.
        !! The window is in scaled coordinates (log10 on log axes), so artist
        !! points are transformed with the axis scales before scoring.
        type(legend_t), intent(inout) :: legend
        type(plot_data_t), intent(in) :: plots(:)
        integer, intent(in) :: plot_count
        real(wp), intent(in) :: x_min, x_max, y_min, y_max
        integer, intent(in) :: pixel_plot_width, pixel_plot_height
        character(len=*), intent(in), optional :: xscale, yscale
        real(wp), intent(in), optional :: symlog_threshold, symlog_base, &
                                          symlog_linscale

        character(len=256), allocatable :: labels(:)
        real(wp), allocatable :: ax(:), ay(:), rectangles(:, :)
        integer, allocatable :: paths(:)
        real(wp) :: data_width, data_height
        integer :: i

        if (legend%position /= LEGEND_BEST) then
            if (.not. legend%automatic_position) return
        end if
        legend%automatic_position = .true.
        if (legend%num_entries == 0) return

        data_width = x_max - x_min
        data_height = y_max - y_min
        if (data_width <= 0.0_wp .or. data_height <= 0.0_wp) then
            legend%position = 2  ! LEGEND_UPPER_RIGHT fallback
            return
        end if

        allocate(labels(legend%num_entries))
        do i = 1, legend%num_entries
            labels(i) = legend%entries(i)%label
        end do

        call collect_artist_points(plots, plot_count, x_min, y_min, &
                                   ax, ay, paths, rectangles)
        call scale_artist_points(ax, ay, rectangles, x_min, y_min, xscale, &
                                 yscale, symlog_threshold, symlog_base, &
                                 symlog_linscale)

        legend%position = choose_best_legend_position(labels, data_width, &
            data_height, legend%num_entries, ax, ay, &
            pixel_plot_width, pixel_plot_height, paths, rectangles)
    end subroutine resolve_best_legend_position

    subroutine scale_artist_points(ax, ay, rectangles, x_min, y_min, xscale, &
                                   yscale, threshold, base, linscale)
        !! Map window-relative data coordinates to window-relative scaled ones.
        real(wp), intent(inout) :: ax(:), ay(:), rectangles(:, :)
        real(wp), intent(in) :: x_min, y_min
        character(len=*), intent(in), optional :: xscale, yscale
        real(wp), intent(in), optional :: threshold, base, linscale
        character(len=16) :: xs, ys
        real(wp) :: thr
        integer :: i

        xs = 'linear'; if (present(xscale)) xs = xscale
        ys = 'linear'; if (present(yscale)) ys = yscale
        thr = 1.0_wp; if (present(threshold)) thr = threshold
        if (trim(xs) /= 'linear') then
            do i = 1, size(ax)
                ax(i) = scaled(ax(i), xs, x_min)
            end do
            do i = 1, size(rectangles, 2)
                rectangles(1, i) = scaled(rectangles(1, i), xs, x_min)
                rectangles(3, i) = scaled(rectangles(3, i), xs, x_min)
            end do
        end if
        if (trim(ys) /= 'linear') then
            do i = 1, size(ay)
                ay(i) = scaled(ay(i), ys, y_min)
            end do
            do i = 1, size(rectangles, 2)
                rectangles(2, i) = scaled(rectangles(2, i), ys, y_min)
                rectangles(4, i) = scaled(rectangles(4, i), ys, y_min)
            end do
        end if

    contains

        real(wp) function scaled(relative, scale, origin)
            !! The collected points are data minus the scaled window origin.
            real(wp), intent(in) :: relative, origin
            character(len=*), intent(in) :: scale

            scaled = apply_scale_transform(relative + origin, scale, thr, base, &
                                           linscale) - origin
        end function scaled
    end subroutine scale_artist_points

    subroutine collect_artist_points(plots, plot_count, x_min, y_min, &
                                     ax, ay, paths, rectangles)
        !! Build artist sample points in data-window-relative coordinates.
        type(plot_data_t), intent(in) :: plots(:)
        integer, intent(in) :: plot_count
        real(wp), intent(in) :: x_min, y_min
        real(wp), allocatable, intent(out) :: ax(:), ay(:), rectangles(:, :)
        integer, allocatable, intent(out) :: paths(:)

        integer :: i, n, path_id
        real(wp), allocatable :: px(:), py(:)

        allocate(ax(0), ay(0), paths(0), rectangles(4, 0))
        n = min(plot_count, size(plots))
        do i = 1, n
            path_id = i
            select case (plots(i)%plot_type)
            case (PLOT_TYPE_PIE)
                cycle
            case (PLOT_TYPE_BAR)
                call bar_points(plots(i), px, py)
                call append_rectangles(rectangles, px, py, x_min, y_min)
                cycle
            case (PLOT_TYPE_BOXPLOT)
                call boxplot_points(plots(i), px, py)
            case (PLOT_TYPE_HISTOGRAM)
                call histogram_points(plots(i), px, py)
                call append_rectangles(rectangles, px, py, x_min, y_min)
                cycle
            case (PLOT_TYPE_SCATTER)
                call line_points(plots(i), px, py)
                path_id = 0
            case default
                call line_points(plots(i), px, py)
            end select
            call append_relative(ax, ay, px, py, x_min, y_min)
            paths = [paths, spread(path_id, 1, min(size(px), size(py)))]
        end do
    end subroutine collect_artist_points

    subroutine append_rectangles(boxes, x, y, x_min, y_min)
        real(wp), allocatable, intent(inout) :: boxes(:, :)
        real(wp), intent(in) :: x(:), y(:), x_min, y_min
        real(wp), allocatable :: combined(:, :)
        integer :: old, added, i, first, last

        old = size(boxes, 2)
        added = min(size(x), size(y))/4
        allocate(combined(4, old + added))
        combined(:, 1:old) = boxes
        do i = 1, added
            first = 4*(i - 1) + 1
            last = first + 3
            combined(:, old + i) = [minval(x(first:last)) - x_min, &
                minval(y(first:last)) - y_min, maxval(x(first:last)) - x_min, &
                maxval(y(first:last)) - y_min]
        end do
        call move_alloc(combined, boxes)
    end subroutine append_rectangles

    subroutine append_relative(ax, ay, px, py, x_min, y_min)
        !! Append (px, py) to (ax, ay), shifted to data-window-relative coords.
        real(wp), allocatable, intent(inout) :: ax(:), ay(:)
        real(wp), allocatable, intent(in) :: px(:), py(:)
        real(wp), intent(in) :: x_min, y_min
        real(wp), allocatable :: tx(:), ty(:)
        integer :: old, add

        if (.not. allocated(px) .or. .not. allocated(py)) return
        add = min(size(px), size(py))
        if (add == 0) return
        old = size(ax)
        allocate(tx(old + add), ty(old + add))
        if (old > 0) then
            tx(1:old) = ax
            ty(1:old) = ay
        end if
        tx(old + 1:old + add) = px(1:add) - x_min
        ty(old + 1:old + add) = py(1:add) - y_min
        call move_alloc(tx, ax)
        call move_alloc(ty, ay)
    end subroutine append_relative

    subroutine line_points(plot, px, py)
        !! Vertices of line/scatter-style plots.
        type(plot_data_t), intent(in) :: plot
        real(wp), allocatable, intent(out) :: px(:), py(:)
        integer :: n

        if (.not. allocated(plot%x) .or. .not. allocated(plot%y)) then
            allocate(px(0), py(0))
            return
        end if
        n = min(size(plot%x), size(plot%y))
        px = plot%x(1:n)
        py = plot%y(1:n)
    end subroutine line_points

    subroutine bar_points(plot, px, py)
        !! Four corners of each bar rectangle.
        type(plot_data_t), intent(in) :: plot
        real(wp), allocatable, intent(out) :: px(:), py(:)
        integer :: i, n, k
        real(wp) :: hw, base, top, lo_x, hi_x, lo_y, hi_y, w

        if (.not. allocated(plot%bar_x) .or. .not. allocated(plot%bar_heights)) then
            allocate(px(0), py(0))
            return
        end if
        n = min(size(plot%bar_x), size(plot%bar_heights))
        if (n <= 0) then
            allocate(px(0), py(0))
            return
        end if
        w = abs(plot%bar_width)
        if (w <= 0.0_wp) w = DEFAULT_BAR_WIDTH
        hw = 0.5_wp * w
        allocate(px(4 * n), py(4 * n))
        do i = 1, n
            base = 0.0_wp
            if (allocated(plot%bar_bottom)) then
                if (i <= size(plot%bar_bottom)) base = plot%bar_bottom(i)
            end if
            top = base + plot%bar_heights(i)
            if (plot%bar_horizontal) then
                lo_x = min(base, top); hi_x = max(base, top)
                lo_y = plot%bar_x(i) - hw; hi_y = plot%bar_x(i) + hw
            else
                lo_x = plot%bar_x(i) - hw; hi_x = plot%bar_x(i) + hw
                lo_y = min(base, top); hi_y = max(base, top)
            end if
            k = 4 * (i - 1)
            px(k + 1:k + 4) = [lo_x, hi_x, hi_x, lo_x]
            py(k + 1:k + 4) = [lo_y, lo_y, hi_y, hi_y]
        end do
    end subroutine bar_points

    subroutine boxplot_points(plot, px, py)
        !! Box rectangle corners plus whisker extents.
        type(plot_data_t), intent(in) :: plot
        real(wp), allocatable, intent(out) :: px(:), py(:)
        real(wp) :: pos, hw, lo, hi, wlo, whi

        if (.not. allocated(plot%box_data)) then
            allocate(px(0), py(0))
            return
        end if
        if (size(plot%box_data) == 0) then
            allocate(px(0), py(0))
            return
        end if
        pos = plot%position
        hw = 0.5_wp * plot%width
        lo = plot%q1; hi = plot%q3
        wlo = plot%whisker_low; whi = plot%whisker_high
        if (plot%horizontal) then
            px = [lo, hi, hi, lo, wlo, whi]
            py = [pos - hw, pos - hw, pos + hw, pos + hw, pos, pos]
        else
            px = [pos - hw, pos + hw, pos + hw, pos - hw, pos, pos]
            py = [lo, lo, hi, hi, wlo, whi]
        end if
    end subroutine boxplot_points

    subroutine histogram_points(plot, px, py)
        !! Bar corners reconstructed from histogram bin edges and counts.
        type(plot_data_t), intent(in) :: plot
        real(wp), allocatable, intent(out) :: px(:), py(:)
        integer :: i, n, k

        if (.not. allocated(plot%hist_bin_edges) .or. &
            .not. allocated(plot%hist_counts)) then
            allocate(px(0), py(0))
            return
        end if
        n = min(size(plot%hist_bin_edges) - 1, size(plot%hist_counts))
        if (n <= 0) then
            allocate(px(0), py(0))
            return
        end if
        allocate(px(4 * n), py(4 * n))
        do i = 1, n
            k = 4 * (i - 1)
            px(k + 1:k + 4) = [plot%hist_bin_edges(i), plot%hist_bin_edges(i + 1), &
                               plot%hist_bin_edges(i + 1), plot%hist_bin_edges(i)]
            py(k + 1:k + 4) = [0.0_wp, 0.0_wp, plot%hist_counts(i), plot%hist_counts(i)]
        end do
    end subroutine histogram_points

end module fortplot_legend_best
