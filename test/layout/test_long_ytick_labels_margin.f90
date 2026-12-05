program test_long_ytick_labels_margin
    !! Long categorical y tick labels of a horizontal bar chart must stay
    !! inside the figure: the left margin grows to fit them instead of the
    !! glyphs being clipped at the canvas edge.
    !!
    !! Oracle: the leftmost dark (ink) column of the rendered image. A label
    !! that runs past the left edge leaves ink in column 0. PNG is read from
    !! the raster buffer, PDF through pdftoppm.
    use fortplot
    use fortplot_global, only: global_figure
    use fortplot_raster, only: raster_context
    use fortplot_test_output_helpers, only: ensure_test_output_dir
    use fortplot_test_raster_probe, only: rasterize_pdf, have_command
    use, intrinsic :: iso_fortran_env, only: wp => real64
    implicit none

    integer, parameter :: MIN_EDGE_PX = 2
    character(len=:), allocatable :: dir
    integer :: failures
    logical :: pdf_ok

    call ensure_test_output_dir('long_ytick_labels_margin', dir)
    failures = 0
    pdf_ok = have_command('pdftoppm')
    if (.not. pdf_ok) print *, 'SKIPPED PDF part: pdftoppm not available'

    call render(.false.)
    call save_and_check(dir//'barh_long_labels')
    call render(.true.)
    call save_and_check(dir//'barh_long_labels_ylabel')

    if (failures > 0) then
        print '(a,i0,a)', ' FAIL: ', failures, ' clipped y tick label check(s)'
        stop 1
    end if
    print *, 'PASS: long y tick labels stay inside the figure'

contains

    subroutine render(with_ylabel)
        logical, intent(in) :: with_ylabel
        real(wp) :: pos(4), widths(4)
        character(len=40) :: labels(4)

        pos = [1.0_wp, 2.0_wp, 3.0_wp, 4.0_wp]
        widths = [3.0_wp, 5.0_wp, 2.0_wp, 4.0_wp]
        labels(1) = 'long category label number one'
        labels(2) = 'second rather long category'
        labels(3) = 'third category label'
        labels(4) = 'fourth category with long text'

        call figure(figsize=[7.5_wp, 4.0_wp])
        call barh(pos, widths)
        call set_yticks(pos, labels)
        if (with_ylabel) call ylabel('category')
    end subroutine render

    subroutine save_and_check(stem)
        character(len=*), intent(in) :: stem
        integer(1), allocatable :: img(:)
        integer :: w, h
        logical :: ok

        call savefig(stem//'.png')
        select type (bk => global_figure%state%backend)
        class is (raster_context)
            call check(bk%raster%image_data, bk%width, bk%height, stem//'.png')
        class default
            error stop 'expected a raster backend'
        end select
        if (.not. pdf_ok) return
        call savefig(stem//'.pdf')
        call rasterize_pdf(stem//'.pdf', 100, img, w, h, ok)
        if (.not. ok) error stop 'pdftoppm failed'
        call check(img, w, h, stem//'.pdf')
    end subroutine save_and_check

    subroutine check(img, w, h, what)
        integer(1), intent(in) :: img(:)
        integer, intent(in) :: w, h
        character(len=*), intent(in) :: what
        integer :: row, col, first_ink

        first_ink = w
        outer: do col = 0, w - 1
            do row = 0, h - 1
                if (dark(img, w, col, row)) then
                    first_ink = col
                    exit outer
                end if
            end do
        end do outer
        print '(1x,2a,i0)', what, ': leftmost ink column (px) ', first_ink
        if (first_ink < MIN_EDGE_PX) then
            print *, 'FAIL: y tick labels clipped at the left edge in ', what
            failures = failures + 1
        end if
    end subroutine check

    logical function dark(img, w, col, row)
        integer(1), intent(in) :: img(:)
        integer, intent(in) :: w, col, row
        integer :: k, c(3)
        do k = 1, 3
            c(k) = iand(int(img(3*(row*w + col) + k)), 255)
        end do
        dark = maxval(c) < 160
    end function dark

end program test_long_ytick_labels_margin
