program test_svg_axis_ticks
    !! SVG tick labels must match the other backends: nice numbers on linear
    !! axes, powers of ten on log axes and explicit ticks when they are set.
    use fortplot
    use fortplot_system_runtime, only: create_directory_runtime
    implicit none

    character(len=*), parameter :: dir = 'build/test/output/'
    character(len=64) :: xl(32), yl(32)
    integer :: nx, ny, i
    logical :: ok, failed
    real(wp) :: n(11), err(11), x(11)

    failed = .false.
    call create_directory_runtime(dir, ok)

    do i = 1, 11
        n(i) = real(i + 1, wp)
        err(i) = 0.35_wp*10.0_wp**(-1.5_wp*real(i - 1, wp))
        x(i) = real(i - 1, wp)
    end do

    call figure()
    call plot(n, err, marker='o')
    call set_yscale('log')
    call savefig(dir//'svg_ticks_log.svg')
    call read_tick_labels(dir//'svg_ticks_log.svg', xl, nx, yl, ny)
    call expect('log x', xl, nx, [character(len=64) :: '2', '4', '6', '8', '10', '12'])
    call expect('log y', yl(1:2), 2, [character(len=64) :: &
        '10<tspan baseline-shift="super" font-size="7">-16</tspan>', &
        '10<tspan baseline-shift="super" font-size="7">-15</tspan>'])
    if (ny /= 17) call fail('log y has 17 decades', ny)

    call figure()
    call plot(x, 0.1_wp*x)
    call savefig(dir//'svg_ticks_linear.svg')
    call read_tick_labels(dir//'svg_ticks_linear.svg', xl, nx, yl, ny)
    call expect('linear x', xl, nx, [character(len=64) :: '0', '2', '4', '6', '8', '10'])
    call expect('linear y', yl, ny, [character(len=64) :: &
        '0.0', '0.2', '0.4', '0.6', '0.8', '1.0'])

    call figure()
    call plot(x, 0.1_wp*x)
    call set_xticks([1.0_wp, 5.0_wp, 9.0_wp], [character(len=4) :: 'a', 'b', 'c'])
    call set_yticks([0.25_wp, 0.75_wp], [character(len=4) :: 'lo', 'hi'])
    call savefig(dir//'svg_ticks_explicit.svg')
    call read_tick_labels(dir//'svg_ticks_explicit.svg', xl, nx, yl, ny)
    call expect('explicit x', xl, nx, [character(len=64) :: 'a', 'b', 'c'])
    call expect('explicit y', yl, ny, [character(len=64) :: 'lo', 'hi'])

    if (failed) stop 1
    print '(A)', 'PASS: SVG ticks follow the shared tick locator and explicit ticks'

contains

    subroutine read_tick_labels(path, xlab, nxl, ylab, nyl)
        !! Tick labels in drawing order: x labels are centred, y labels end-aligned.
        character(len=*), intent(in) :: path
        character(len=64), intent(out) :: xlab(:), ylab(:)
        integer, intent(out) :: nxl, nyl
        character(len=2048) :: line
        integer :: unit, ios, a, b

        nxl = 0
        nyl = 0
        xlab = ''
        ylab = ''
        open (newunit=unit, file=path, status='old', action='read', iostat=ios)
        if (ios /= 0) error stop 'cannot open SVG output'
        do
            read (unit, '(A)', iostat=ios) line
            if (ios /= 0) exit
            if (index(line, '<text') == 0 .or. index(line, 'font-size="10"') == 0) cycle
            a = index(line, '">') + 2
            b = index(line, '</text>', back=.true.) - 1
            if (index(line, 'text-anchor="middle"') > 0) then
                nxl = nxl + 1
                xlab(nxl) = line(a:b)
            else if (index(line, 'text-anchor="end"') > 0) then
                nyl = nyl + 1
                ylab(nyl) = line(a:b)
            end if
        end do
        close (unit)
    end subroutine read_tick_labels

    subroutine expect(what, got, ngot, want)
        character(len=*), intent(in) :: what
        character(len=64), intent(in) :: got(:)
        integer, intent(in) :: ngot
        character(len=64), intent(in) :: want(:)
        integer :: k

        if (ngot /= size(want)) then
            print '(A,I0,A,I0)', 'FAIL: '//what//' tick count ', ngot, &
                ' expected ', size(want)
            print '(*(A,:,", "))', (trim(got(k)), k=1, ngot)
            failed = .true.
            return
        end if
        do k = 1, ngot
            if (got(k) /= want(k)) then
                print '(A)', 'FAIL: '//what//' label "'//trim(got(k))// &
                    '" expected "'//trim(want(k))//'"'
                failed = .true.
            end if
        end do
    end subroutine expect

    subroutine fail(what, value)
        character(len=*), intent(in) :: what
        integer, intent(in) :: value

        print '(A,I0)', 'FAIL: '//what//', got ', value
        failed = .true.
    end subroutine fail

end program test_svg_axis_ticks
