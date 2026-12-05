module fortplot_ytick_label_margin
    !! Widen the left margin of a single-axis figure so explicit y tick labels
    !! (set_yticks with labels) and the y axis label fit inside the canvas.
    !!
    !! The default left edge (matplotlib's figure.subplot.left) only holds short
    !! numeric labels. Long categorical labels, as on a horizontal bar chart,
    !! were drawn right-aligned against the spine and ran off the left edge.
    !! The reserve is measured with the same text metrics and pads the backends
    !! use to place the labels, and the edge only ever moves right.

    use, intrinsic :: iso_fortran_env, only: wp => real64
    use fortplot_figure_initialization, only: figure_state_t
    use fortplot_raster, only: raster_context
    use fortplot_pdf, only: pdf_context
    implicit none

    private
    public :: reserve_ytick_label_left_space

contains

    subroutine reserve_ytick_label_left_space(state)
        type(figure_state_t), intent(inout) :: state
        logical :: has_ylabel
        integer :: need

        if (.not. state%custom_yticks_set) return
        if (.not. allocated(state%custom_ytick_labels)) return
        if (size(state%custom_ytick_labels) == 0) return

        has_ylabel = .false.
        if (allocated(state%ylabel)) has_ylabel = len_trim(state%ylabel) > 0

        select type (bk => state%backend)
        class is (raster_context)
            need = raster_left_need(bk, state%custom_ytick_labels, has_ylabel)
            call shift_left_edge(bk%plot_area%left, bk%plot_area%width, need)
        class is (pdf_context)
            need = pdf_left_need(state%custom_ytick_labels, has_ylabel)
            call shift_left_edge(bk%plot_area%left, bk%plot_area%width, need)
        class default
        end select
    end subroutine reserve_ytick_label_left_space

    subroutine shift_left_edge(left, width, need)
        integer, intent(inout) :: left, width
        integer, intent(in) :: need
        integer :: shift

        shift = min(need - left, width - 1)
        if (shift <= 0) return
        left = left + shift
        width = width - shift
    end subroutine shift_left_edge

    integer function raster_left_need(bk, labels, has_ylabel) result(need)
        !! Pixels from the canvas edge to the spine, mirroring
        !! raster_draw_y_axis_tick_labels_only and compute_ylabel_x_pos.
        use fortplot_constants, only: TICK_MARK_LENGTH, CANVAS_EDGE_PADDING_PX, &
                                      MIN_LABEL_MARGIN_PX, AXIS_LABEL_PAD_PT, &
                                      REFERENCE_DPI
        use fortplot_raster_core, only: scale_px, pt2px
        use fortplot_raster_ticks, only: Y_TICK_LABEL_RIGHT_PAD, &
                                         resolve_tick_font_px
        use fortplot_text_rendering, only: calculate_text_width_with_size, &
                                           calculate_text_height_with_size, &
                                           DEFAULT_FONT_SIZE
        use fortplot_text_helpers, only: prepare_text_for_raster
        class(raster_context), intent(in) :: bk
        character(len=*), intent(in) :: labels(:)
        logical, intent(in) :: has_ylabel
        character(len=600) :: escaped
        real(wp) :: font_px
        integer :: i, max_w, ylabel_w

        font_px = resolve_tick_font_px(bk%raster)
        max_w = 0
        do i = 1, size(labels)
            call prepare_text_for_raster(labels(i), escaped)
            max_w = max(max_w, calculate_text_width_with_size(trim(escaped), &
                                                              font_px))
        end do

        need = scale_px(TICK_MARK_LENGTH, bk%raster%dpi) + &
               scale_px(Y_TICK_LABEL_RIGHT_PAD, bk%raster%dpi) + max_w
        if (has_ylabel) then
            ylabel_w = calculate_text_height_with_size( &
                       real(DEFAULT_FONT_SIZE, wp)*bk%raster%dpi/REFERENCE_DPI)
            need = need + nint(pt2px(AXIS_LABEL_PAD_PT, bk%raster%dpi)) + ylabel_w + &
                   max(MIN_LABEL_MARGIN_PX, ylabel_w/4)
        else
            need = need + scale_px(CANVAS_EDGE_PADDING_PX, bk%raster%dpi)
        end if
    end function raster_left_need

    integer function pdf_left_need(labels, has_ylabel) result(need)
        !! Points from the page edge to the spine, mirroring the PDF y tick
        !! label and rotated y label placement.
        use fortplot_constants, only: AXIS_LABEL_PAD_PT, CANVAS_EDGE_PADDING_PX, &
                                      REFERENCE_DPI
        use fortplot_pdf_core, only: PDF_TICK_LABEL_SIZE, PDF_LABEL_SIZE, &
                                     PDF_Y_TICK_LABEL_PAD
        use fortplot_pdf_text, only: estimate_pdf_text_width
        character(len=*), intent(in) :: labels(:)
        logical, intent(in) :: has_ylabel
        real(wp) :: max_w, need_pt
        integer :: i

        max_w = 0.0_wp
        do i = 1, size(labels)
            max_w = max(max_w, estimate_pdf_text_width(trim(labels(i)), &
                                                       PDF_TICK_LABEL_SIZE))
        end do

        need_pt = PDF_Y_TICK_LABEL_PAD + max_w + &
                  real(CANVAS_EDGE_PADDING_PX, wp)*72.0_wp/REFERENCE_DPI
        if (has_ylabel) then
            need_pt = need_pt + AXIS_LABEL_PAD_PT + 0.207_wp*PDF_LABEL_SIZE + &
                      1.2_wp*PDF_LABEL_SIZE
        end if
        need = ceiling(need_pt)
    end function pdf_left_need

end module fortplot_ytick_label_margin
