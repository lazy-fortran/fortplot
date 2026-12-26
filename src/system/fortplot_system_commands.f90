module fortplot_system_commands
    use fortstd_status, only: status_t
    use fortstd_system, only: program_find
    use fortplot_system_viewer, only: launch_system_viewer
    implicit none
    private

    public :: open_with_default_app_runtime
    public :: check_command_available_runtime

contains

    subroutine open_with_default_app_runtime(filename, success)
        character(len=*), intent(in) :: filename
        logical, intent(out) :: success

        call launch_system_viewer(filename, success)
    end subroutine open_with_default_app_runtime

    subroutine check_command_available_runtime(command_name, available)
        character(len=*), intent(in) :: command_name
        logical, intent(out) :: available
        character(len=:), allocatable :: path
        type(status_t) :: status

        available = .false.
        if (len_trim(command_name) == 0) return
        call program_find(trim(command_name), path, status)
        available = status%ok()
    end subroutine check_command_available_runtime

end module fortplot_system_commands
