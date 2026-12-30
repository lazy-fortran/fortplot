submodule(fortplot_figure_core) fortplot_figure_core_datetime

   use fortplot_figure_management, only: figure_savefig_with_status, &
                                           figure_show
   use fortplot_figure_core_io, only: svg_text_figure
    implicit none

contains

    module subroutine add_plot_datetime(self, x, y, label, linestyle, color, alpha)
        class(figure_t), intent(inout) :: self
        type(datetime_t), intent(in) :: x(:)
        real(wp), contiguous, intent(in) :: y(:)
        character(len=*), intent(in), optional :: label, linestyle
        real(wp), intent(in), optional :: color(3)
        real(wp), intent(in), optional :: alpha

        real(wp), allocatable :: x_seconds(:)
        integer :: i, n

        call self%set_xscale('date')

        n = size(x)
        allocate (x_seconds(n))
        do i = 1, n
            x_seconds(i) = real(datetime_to_unix_seconds(x(i)), wp)
        end do

        call core_add_plot(self%plots, self%state, x_seconds, y, label, linestyle, &
                           color, alpha, self%plot_count)
    end subroutine add_plot_datetime

    module subroutine savefig(self, filename, blocking)
        class(figure_t), intent(inout) :: self
        character(len=*), intent(in) :: filename
        logical, intent(in), optional :: blocking
        integer :: status

        call self%savefig_with_status(filename, status, blocking)
    end subroutine savefig

    module subroutine savefig_with_status(self, filename, status, blocking)
        class(figure_t), intent(inout) :: self
        character(len=*), intent(in) :: filename
        integer, intent(out) :: status
        logical, intent(in), optional :: blocking

        if (allocated(self%subplots_array) .and. &
            self%subplot_rows > 0 .and. self%subplot_cols > 0) then
            call figure_savefig_with_status(self%state, self%plots, &
                self%plot_count, filename, status, &
                annotations=self%annotations, &
                annotation_count=self%annotation_count, &
                subplots_array=self%subplots_array, &
                subplot_rows=self%subplot_rows, &
                subplot_cols=self%subplot_cols)
        else
            call figure_savefig_with_status(self%state, self%plots, &
                self%plot_count, filename, status, &
                annotations=self%annotations, &
                annotation_count=self%annotation_count)
        end if
    end subroutine savefig_with_status

    module subroutine svg_text(self, text, room)
        class(figure_t), intent(inout) :: self
        character(len=:), allocatable, intent(out) :: text
        integer, intent(in), optional :: room(4)

        if (allocated(self%subplots_array) .and. &
            self%subplot_rows > 0 .and. self%subplot_cols > 0) then
            call svg_text_figure(self%state, self%plots, self%plot_count, text, &
                self%annotations, self%annotation_count, self%subplots_array, &
                self%subplot_rows, self%subplot_cols, room=room)
        else
            call svg_text_figure(self%state, self%plots, self%plot_count, text, &
                self%annotations, self%annotation_count, room=room)
        end if
    end subroutine svg_text

    module subroutine show(self, blocking)
        class(figure_t), intent(inout) :: self
        logical, intent(in), optional :: blocking

        if (allocated(self%subplots_array) .and. &
            self%subplot_rows > 0 .and. self%subplot_cols > 0) then
            call figure_show(self%state, self%plots, &
                self%plot_count, blocking, &
                annotations=self%annotations, &
                annotation_count=self%annotation_count, &
                subplots_array=self%subplots_array, &
                subplot_rows=self%subplot_rows, &
                subplot_cols=self%subplot_cols)
        else
            call figure_show(self%state, self%plots, &
                self%plot_count, blocking, &
                annotations=self%annotations, &
                annotation_count=self%annotation_count)
        end if
    end subroutine show

    module subroutine set_xaxis_date_format(self, format)
        class(figure_t), intent(inout) :: self
        character(len=*), intent(in) :: format

        call core_set_xaxis_date_format(self%state, format)
    end subroutine set_xaxis_date_format

    module subroutine set_yaxis_date_format(self, format)
        class(figure_t), intent(inout) :: self
        character(len=*), intent(in) :: format

        call core_set_yaxis_date_format(self%state, format)
    end subroutine set_yaxis_date_format

end submodule fortplot_figure_core_datetime
