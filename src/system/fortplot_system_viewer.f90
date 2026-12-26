module fortplot_system_viewer
    !! System viewer launching for show() functionality
    !! Handles platform-specific viewer launching and graphical session detection
    use fortstd_system, only: folder_temporary, system_name, system_process_id
    use fortplot_logging, only: log_info, log_error
    implicit none
    private

    public :: launch_system_viewer
    public :: has_graphical_session
    public :: get_temp_filename
    public :: cleanup_temp_file

contains

    function has_graphical_session() result(has_display)
        !! Check if a graphical session is available
        !! Returns .true. if X11, Wayland, macOS GUI, or Windows GUI available
        logical :: has_display
        character(len=256) :: display_var, wayland_var, session_type, ssh_var

        has_display = .false.
        if (system_name() == 'windows') then
            has_display = .true.
            return
        end if

        if (system_name() == 'macos') then
            call get_environment_variable('SSH_CONNECTION', ssh_var)
            has_display = len_trim(ssh_var) == 0
            return
        end if

        call get_environment_variable('DISPLAY', display_var)
        if (len_trim(display_var) > 0) then
            has_display = .true.
            return
        end if

        call get_environment_variable('WAYLAND_DISPLAY', wayland_var)
        if (len_trim(wayland_var) > 0) then
            has_display = .true.
            return
        end if

        call get_environment_variable('XDG_SESSION_TYPE', session_type)
        if (trim(session_type) == 'wayland' .or. trim(session_type) == 'x11') then
            has_display = .true.
            return
        end if
    end function has_graphical_session

    subroutine launch_system_viewer(filename, success)
        !! Launch system viewer for file
        !! Uses xdg-open on Linux, open on macOS, start on Windows
        character(len=*), intent(in) :: filename
        logical, intent(out) :: success
        character(len=1024) :: command
        integer :: stat

        success = .false.

        command = get_viewer_command(filename)
        if (len_trim(command) == 0) then
            call log_error("No suitable viewer command found for platform")
            return
        end if

        call log_info("Launching viewer: "//trim(command))
        call execute_command_line(trim(command), exitstat=stat)

        if (stat == 0) then
            success = .true.
        else
            call log_error("Failed to launch viewer (exit status "// &
                           trim(int_to_str(stat))//")")
        end if
    end subroutine launch_system_viewer

    function get_viewer_command(filename) result(command)
        !! Get platform-specific viewer command
        character(len=*), intent(in) :: filename
        character(len=1024) :: command

        command = ''

        select case (system_name())
        case ('linux')
            command = 'xdg-open "'//trim(filename)//'" >/dev/null 2>&1 &'
        case ('macos')
            command = 'open "'//trim(filename)//'"'
        case ('windows')
            command = 'start "" "'//trim(filename)//'"'
        case default
            command = ''
        end select
    end function get_viewer_command

    subroutine get_temp_filename(extension, filename)
        !! Generate unique temporary filename with proper platform handling
        character(len=*), intent(in) :: extension
        character(len=*), intent(out) :: filename
        character(len=:), allocatable :: tempdir
        integer :: clk_count

        call folder_temporary(tempdir)
        call system_clock(clk_count)
        write (filename, '(A,A,I0,A,I0,A)') tempdir, '/fortplot_show_', &
            system_process_id(), '_', clk_count, trim(extension)
    end subroutine get_temp_filename

    subroutine cleanup_temp_file(filename)
        !! Remove temporary file (best effort, no error on failure)
        character(len=*), intent(in) :: filename
        integer :: stat
        logical :: exists

        inquire (file=trim(filename), exist=exists)
        if (exists) then
            open (newunit=stat, file=trim(filename), status='old', iostat=stat)
            if (stat == 0) then
                close (stat, status='delete', iostat=stat)
            end if
        end if
    end subroutine cleanup_temp_file

    function int_to_str(i) result(str)
        !! Convert integer to string
        integer, intent(in) :: i
        character(len=32) :: str
        write (str, '(I0)') i
    end function int_to_str

end module fortplot_system_viewer
