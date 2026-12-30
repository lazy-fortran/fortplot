program test_svg_page
    !! A figure as an <svg> element for a web page: one element for each line,
    !! the colours of the page, and attributes that lead back to the data.
    use, intrinsic :: iso_fortran_env, only: wp => real64
    use fortplot, only: figure_t
    implicit none

    integer, parameter :: n = 600
    type(figure_t) :: figure
    character(len=:), allocatable :: text
    real(wp) :: x(n), y(n), area(4), view(4), first(2), last(2)
    integer :: i

    x = [(real(i, wp), i=1, n)]
    y = 5.0_wp + 3.0_wp*sin(x/40.0_wp)
    call figure%initialize(640, 240)
    call figure%add_plot(x, y, linestyle='--')
    call figure%set_ylabel('pages & <errors>')
    call figure%svg_text(text)

    call need(index(text, '<svg ') == 1, 'begins with the element')
    call need(count_of('<polyline') == 1, 'one element for the whole line')
    call need(count_of('stroke-dasharray') == 1, 'the dash pattern runs along the line')
    call need(count_of('"black"') == 0 .and. count_of('"white"') == 0, 'no colours of its own')
    call need(count_of('stroke="currentColor"') > 4, 'frame and ticks in the colour of the page')
    call need(index(text, '>pages &amp; &lt;errors&gt;</text>') > 0, 'escaped label')

    call numbers_of('data-area', area)
    call numbers_of('data-view', view)
    call points_of_line(first, last)
    call need(all(abs(first - place(x(1), y(1))) < 0.002_wp), 'first point by the attributes')
    call need(all(abs(last - place(x(n), y(n))) < 0.002_wp), 'last point by the attributes')

    ! grid lines stand at the ticks, those of the figure and own ones
    call figure%grid(.true.)
    call figure%svg_text(text)
    call need(count_of('stroke="rgb(176.0,176.0,176.0)"') == count_of('font-size="10"'), 'a grid line for each tick')
    call figure%set_yticks([2.5_wp, 7.0_wp], ['low ', 'high'])
    call figure%svg_text(text)
    call need(count_of('stroke="rgb(176.0,176.0,176.0)"') == count_of('font-size="10"'), 'a grid line for each own tick')

    ! own room around the axes, unless it leaves nothing for them
    call figure%svg_text(text, room=[50, 7, 9, 21])
    call numbers_of('data-area', area)
    call need(all(abs(area - [50, 9, 583, 210]) < 0.002_wp), 'the room that was asked for')
    call points_of_line(first, last)
    call need(all(abs(last - place(x(n), y(n))) < 0.002_wp), 'the line within its room')
    call figure%svg_text(text, room=[600, 40, 0, 0])
    call numbers_of('data-area', area)
    call need(all(area(3:4) > 100), 'the usual room when nothing would be left')

    ! a second line begins an element of its own, also where the first one ends
    call figure%initialize(640, 240)
    call figure%add_plot(x(1:300), y(1:300), color=[1.0_wp, 0.0_wp, 0.0_wp])
    call figure%add_plot(x(300:), y(300:), color=[0.0_wp, 0.0_wp, 1.0_wp])
    call figure%svg_text(text)
    call need(count_of('<polyline') == 2, 'one element for each colour')
    print *, 'PASS'

contains

    function place(u, v) result(p)
        real(wp), intent(in) :: u, v
        real(wp) :: p(2)

        p(1) = area(1) + area(3)*(u - view(1))/(view(2) - view(1))
        p(2) = area(2) + area(4)*(view(4) - v)/(view(4) - view(3))
    end function place

    subroutine numbers_of(name, values)
        character(len=*), intent(in) :: name
        real(wp), intent(out) :: values(:)
        integer :: from, length

        from = index(text, name//'="') + len(name) + 2
        length = index(text(from:), '"') - 1
        read (text(from:from + length - 1), *) values
    end subroutine numbers_of

    subroutine points_of_line(first, last)
        real(wp), intent(out) :: first(2), last(2)
        character(len=:), allocatable :: points
        integer :: from

        from = index(text, '<polyline')
        from = from + index(text(from:), 'points="') + 7
        points = text(from:from + index(text(from:), '"') - 2)
        read (points, *) first
        read (points(index(points, ' ', back=.true.):), *) last
    end subroutine points_of_line

    integer function count_of(part) result(count)
        character(len=*), intent(in) :: part
        integer :: from, at

        count = 0
        from = 1
        do
            at = index(text(from:), part)
            if (at == 0) return
            count = count + 1
            from = from + at
        end do
    end function count_of

    subroutine need(is_right, name)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: name

        if (is_right) return
        print *, 'FAIL: ', name
        print *, text(1:min(len(text), 3000))
        stop 1
    end subroutine need
end program test_svg_page
