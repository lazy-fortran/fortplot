module fortplot_file_operations
    use fortstd_status, only: STD_ERR_NOT_FOUND, status_t
    use fortstd_system, only: file_remove, folder_create, folder_exists
    implicit none
    private

    public :: create_directory_runtime
    public :: delete_file_runtime
    public :: check_directory_exists

contains

    subroutine create_directory_runtime(path, success)
        character(len=*), intent(in) :: path
        logical, intent(out) :: success
        type(status_t) :: status

        if (.not. is_valid_path(path)) then
            success = .false.
            return
        end if
        call folder_create(trim(path), status, permissions=int(o'777'), parents=.true.)
        success = status%ok()
    end subroutine create_directory_runtime

    subroutine delete_file_runtime(filename, success)
        character(len=*), intent(in) :: filename
        logical, intent(out) :: success
        type(status_t) :: status

        if (.not. is_valid_path(filename)) then
            success = .false.
            return
        end if

        call file_remove(trim(filename), status)
        success = status%ok() .or. status%code == STD_ERR_NOT_FOUND
    end subroutine delete_file_runtime

    subroutine check_directory_exists(path, exists)
        character(len=*), intent(in) :: path
        logical, intent(out) :: exists

        exists = .false.
        if (len_trim(path) > 0) exists = folder_exists(trim(path))
    end subroutine check_directory_exists

    logical function is_valid_path(path) result(valid)
        character(len=*), intent(in) :: path
        integer :: i, n, code

        n = len_trim(path)
        valid = (n > 0)
        if (.not. valid) return

        do i = 1, n
            code = iachar(path(i:i))
            select case (code)
            case (0, 10, 13)
                valid = .false.
                return
            case default
            end select
        end do
    end function is_valid_path

end module fortplot_file_operations
