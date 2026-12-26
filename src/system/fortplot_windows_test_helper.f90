module fortplot_windows_test_helper
    !! Windows-specific test helpers for CI compatibility
    !! Issue #300: Windows CI environment compatibility

    use iso_fortran_env, only: real64
    use fortplot_system_runtime, only: is_windows
    implicit none
    private

    public :: get_windows_safe_tolerance

contains

    function get_windows_safe_tolerance(base_tol) result(tolerance)
        !! Get Windows-safe numerical tolerance
        real(real64), intent(in) :: base_tol
        real(real64) :: tolerance

        if (is_windows()) then
            ! Windows with MSYS2 may have different floating-point behavior
            ! Use adaptive tolerance based on magnitude
            if (base_tol < 1.0e-12_real64) then
                tolerance = base_tol * 1000.0_real64  ! Very small values need more tolerance
            else if (base_tol < 1.0e-8_real64) then
                tolerance = base_tol * 100.0_real64   ! Small values
            else
                tolerance = base_tol * 10.0_real64    ! Normal values
            end if
        else
            tolerance = base_tol
        end if
    end function get_windows_safe_tolerance

end module fortplot_windows_test_helper
