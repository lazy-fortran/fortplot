program test_readme_first_plot
    !! The README shows the first_plot example program, and the documentation
    !! shows the figure that program writes. Both must stay identical.
    implicit none

    character(len=*), parameter :: readme = 'README.md'
    character(len=*), parameter :: source = &
        'example/fortran/first_plot/first_plot.f90'
    integer, parameter :: max_lines = 64
    character(len=256) :: shown(max_lines), program(max_lines)
    integer :: n_shown, n_program, i

    call read_readme_block(shown, n_shown)
    call read_lines(source, program, n_program)

    if (n_shown /= n_program) then
        print '(A,I0,A,I0)', 'FAIL: README block has ', n_shown, &
            ' lines, first_plot.f90 has ', n_program
        stop 1
    end if
    do i = 1, n_program
        if (shown(i) /= program(i)) then
            print '(A,I0)', 'FAIL: README and first_plot.f90 differ at line ', i
            print '(A)', '  README:  '//trim(shown(i))
            print '(A)', '  program: '//trim(program(i))
            stop 1
        end if
    end do
    print '(A)', 'PASS: README first plot matches example/fortran/first_plot'

contains

    subroutine read_readme_block(lines, n)
        character(len=256), intent(out) :: lines(:)
        integer, intent(out) :: n
        character(len=256) :: line
        integer :: unit, ios
        logical :: in_section, in_block

        n = 0
        in_section = .false.
        in_block = .false.
        open (newunit=unit, file=readme, status='old', action='read', iostat=ios)
        if (ios /= 0) error stop 'cannot open README.md'
        do
            read (unit, '(A)', iostat=ios) line
            if (ios /= 0) exit
            if (in_block) then
                if (line == '```') exit
                n = n + 1
                if (n > size(lines)) error stop 'README block too long'
                lines(n) = line
            else if (in_section) then
                if (line == '```fortran') in_block = .true.
            else if (line == '## First plot') then
                in_section = .true.
            end if
        end do
        close (unit)
        if (.not. in_block) error stop 'no Fortran block under "## First plot"'
    end subroutine read_readme_block

    subroutine read_lines(path, lines, n)
        character(len=*), intent(in) :: path
        character(len=256), intent(out) :: lines(:)
        integer, intent(out) :: n
        character(len=256) :: line
        integer :: unit, ios

        n = 0
        open (newunit=unit, file=path, status='old', action='read', iostat=ios)
        if (ios /= 0) error stop 'cannot open first_plot.f90'
        do
            read (unit, '(A)', iostat=ios) line
            if (ios /= 0) exit
            n = n + 1
            if (n > size(lines)) error stop 'first_plot.f90 too long'
            lines(n) = line
        end do
        close (unit)
    end subroutine read_lines

end program test_readme_first_plot
