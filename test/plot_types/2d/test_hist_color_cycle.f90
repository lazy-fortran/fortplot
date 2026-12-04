program test_hist_color_cycle
    !! Matplotlib draws histogram colours from the line cycle and bar and
    !! scatter colours from the patch cycle (checked with Matplotlib 3.11):
    !! hist, plot -> C0, C1 and scatter, hist -> C0, C0.
    use fortplot, only: figure_t, wp
    implicit none

    real(wp), parameter :: C0(3) = [31.0_wp, 119.0_wp, 180.0_wp]/255.0_wp
    real(wp), parameter :: C1(3) = [255.0_wp, 127.0_wp, 14.0_wp]/255.0_wp
    real(wp), parameter :: data(6) = [1.0_wp, 2.0_wp, 2.0_wp, 3.0_wp, 3.0_wp, 3.0_wp]
    type(figure_t) :: fig
    logical :: failed

    failed = .false.

    call fig%initialize()
    call fig%hist(data, bins=3)
    call fig%add_plot([0.0_wp, 1.0_wp], [0.0_wp, 1.0_wp])
    call check('hist before plot', fig%plots(1)%color, C0)
    call check('plot after hist', fig%plots(2)%color, C1)

    call fig%initialize()
    call fig%add_plot([0.0_wp, 1.0_wp], [0.0_wp, 1.0_wp])
    call fig%hist(data, bins=3)
    call check('hist after plot', fig%plots(2)%color, C1)

    call fig%initialize()
    call fig%scatter([1.0_wp, 2.0_wp], [1.0_wp, 2.0_wp])
    call fig%hist(data, bins=3)
    call check('hist after scatter', fig%plots(2)%color, C0)

    if (failed) stop 1
    print '(A)', 'PASS: histograms advance the line colour cycle'

contains

    subroutine check(what, got, expected)
        character(len=*), intent(in) :: what
        real(wp), intent(in) :: got(3), expected(3)

        if (any(abs(got - expected) > 1.0e-3_wp)) then
            print '(A,3F7.3,A,3F7.3)', 'FAIL: '//what//' colour ', got, &
                ' expected ', expected
            failed = .true.
        end if
    end subroutine check

end program test_hist_color_cycle
