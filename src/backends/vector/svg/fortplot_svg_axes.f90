module fortplot_svg_axes
    !! Standalone SVG axes and label rendering

   use, intrinsic :: iso_fortran_env, only: wp => real64
   use fortplot_pdf_axes_tick_data, only: initialize_tick_arrays, &
      generate_x_axis_ticks, generate_y_axis_ticks
   implicit none

   private
   public :: svg_render_ylabel_impl, svg_draw_axes_labels_impl, xml_escape

   !! SVG user units are pixels at 100 DPI; the tick budget expects points.
   real(wp), parameter, public :: SVG_PT_PER_PX = 0.72_wp

contains

   subroutine svg_render_ylabel_impl(pa_left, pa_bottom, pa_height, ylabel, svg_elem)
      real(wp), intent(in) :: pa_left, pa_bottom, pa_height
      character(len=*), intent(in) :: ylabel
      character(len=:), allocatable, intent(out) :: svg_elem
      real(wp) :: x, y
      character(len=1024) :: local_elem

      x = pa_left - 35.0_wp
      y = pa_bottom + pa_height*0.5_wp

      write (local_elem, '(A,F0.3,A,F0.3,A,A,A)') &
         '<text x="', x, '" y="', y, &
         '" font-family="sans-serif" font-size="12" '// &
         'text-anchor="middle" transform="rotate(-90 ', x, ' ', y, ')">', &
         xml_escape(trim(ylabel)), '</text>'
      svg_elem = trim(local_elem)
   end subroutine svg_render_ylabel_impl

   subroutine svg_draw_axes_labels_impl(svg_content, pa_left, pa_right, pa_bottom, &
         pa_top, xscale, yscale, symlog_threshold, &
         x_min, x_max, y_min, y_max, &
         title, xlabel, ylabel, &
         x_date_format, y_date_format, &
         z_min, z_max, has_3d_plots, &
         custom_xticks, custom_xtick_labels, &
         custom_yticks, custom_ytick_labels, &
         view_x_min, view_x_max, view_y_min, view_y_max)
      character(len=:), allocatable, intent(inout) :: svg_content
      real(wp), intent(in) :: pa_left, pa_right, pa_bottom, pa_top
      character(len=*), intent(in) :: xscale, yscale
      real(wp), intent(in) :: symlog_threshold
      real(wp), intent(in) :: x_min, x_max, y_min, y_max
      character(len=:), allocatable, intent(in), optional :: title, xlabel, ylabel
      character(len=*), intent(in), optional :: x_date_format, y_date_format
      real(wp), intent(in), optional :: z_min, z_max
      logical, intent(in) :: has_3d_plots
      real(wp), intent(in), optional :: custom_xticks(:), custom_yticks(:)
      character(len=*), intent(in), optional :: custom_xtick_labels(:)
      character(len=*), intent(in), optional :: custom_ytick_labels(:)
      real(wp), intent(in), optional :: view_x_min, view_x_max
      real(wp), intent(in), optional :: view_y_min, view_y_max
      character(len=1024) :: elem
      real(wp) :: mid_x, mid_y, vx0, vx1, vy0, vy1

      associate (zmi => z_min, zma => z_max, h3d => has_3d_plots)
      end associate
      vx0 = x_min; vx1 = x_max; vy0 = y_min; vy1 = y_max
      if (present(view_x_min)) vx0 = view_x_min
      if (present(view_x_max)) vx1 = view_x_max
      if (present(view_y_min)) vy0 = view_y_min
      if (present(view_y_max)) vy1 = view_y_max

      write (elem, '(A,F0.3,A,F0.3,A,F0.3,A,F0.3,A)') &
         '<rect x="', pa_left, '" y="', pa_top, '" width="', pa_right - pa_left, &
         '" height="', pa_bottom - pa_top, '" fill="none" stroke="black"/>'
      svg_content = svg_content//trim(elem)//new_line('a')

      call svg_draw_ticks(svg_content, pa_left, pa_right, pa_bottom, pa_top, &
         xscale, yscale, symlog_threshold, x_min, x_max, y_min, y_max, &
         x_date_format, y_date_format, vx0, vx1, vy0, vy1, custom_xticks, &
         custom_xtick_labels, custom_yticks, custom_ytick_labels)

      mid_x = (pa_left + pa_right)/2.0_wp
      mid_y = (pa_top + pa_bottom)/2.0_wp

      if (present(title)) then
         if (len_trim(title) > 0) then
            write (elem, '(A,F0.3,A,F0.3,A,A,A)') &
               '<text x="', mid_x, '" y="', pa_top - 10.0_wp, &
               '" font-family="sans-serif" font-size="14" '// &
               'font-weight="bold" text-anchor="middle">', &
               xml_escape(trim(title)), '</text>'
            svg_content = svg_content//trim(elem)//new_line('a')
         end if
      end if

      if (present(xlabel)) then
         if (len_trim(xlabel) > 0) then
            write (elem, '(A,F0.3,A,F0.3,A,A,A)') &
               '<text x="', mid_x, '" y="', pa_bottom + 35.0_wp, &
               '" font-family="sans-serif" font-size="12" text-anchor="middle">', &
               xml_escape(trim(xlabel)), '</text>'
            svg_content = svg_content//trim(elem)//new_line('a')
         end if
      end if

      if (present(ylabel)) then
         if (len_trim(ylabel) > 0) then
            write (elem, '(A,F0.3,A,F0.3,A,F0.3,A,F0.3,A,A,A)') &
               '<text x="', pa_left - 45.0_wp, '" y="', mid_y, &
               '" font-family="sans-serif" font-size="12" '// &
               'text-anchor="middle" transform="rotate(-90 ', &
               pa_left - 45.0_wp, ' ', mid_y, ')">', &
               xml_escape(trim(ylabel)), '</text>'
            svg_content = svg_content//trim(elem)//new_line('a')
         end if
      end if
   end subroutine svg_draw_axes_labels_impl

   subroutine svg_draw_ticks(svg_content, pa_left, pa_right, pa_bottom, pa_top, &
         xscale, yscale, symlog_threshold, x_min, x_max, y_min, y_max, &
         x_date_format, y_date_format, view_x_min, view_x_max, &
         view_y_min, view_y_max, custom_xticks, &
         custom_xtick_labels, custom_yticks, custom_ytick_labels)
      !! Ticks come from the locator and formatter shared with the PDF and
      !! raster backends, so all formats show the same values.
      character(len=:), allocatable, intent(inout) :: svg_content
      real(wp), intent(in) :: pa_left, pa_right, pa_bottom, pa_top
      character(len=*), intent(in) :: xscale, yscale
      real(wp), intent(in) :: symlog_threshold
      real(wp), intent(in) :: x_min, x_max, y_min, y_max
      character(len=*), intent(in), optional :: x_date_format, y_date_format
      real(wp), intent(in) :: view_x_min, view_x_max, view_y_min, view_y_max
      real(wp), intent(in), optional :: custom_xticks(:), custom_yticks(:)
      character(len=*), intent(in), optional :: custom_xtick_labels(:)
      character(len=*), intent(in), optional :: custom_ytick_labels(:)
      real(wp), allocatable :: xpos(:), ypos(:)
      character(len=50), allocatable :: xlab(:), ylab(:)
      character(len=1024) :: elem
      integer :: i, nx, ny
      real(wp) :: tick_x, tick_y

      call initialize_tick_arrays(pa_right - pa_left, pa_bottom - pa_top, nx, ny, &
         xpos, ypos, xlab, ylab)
      call generate_x_axis_ticks(x_min, x_max, nx, 0.0_wp, &
         (pa_right - pa_left)*SVG_PT_PER_PX, xpos, xlab, xscale, &
         date_format=x_date_format, symlog_threshold=symlog_threshold, &
         custom_xticks=custom_xticks, custom_xtick_labels=custom_xtick_labels, &
         view_min=view_x_min, view_max=view_x_max)
      call generate_y_axis_ticks(y_min, y_max, ny, 0.0_wp, &
         (pa_bottom - pa_top)*SVG_PT_PER_PX, ypos, ylab, yscale, &
         date_format=y_date_format, symlog_threshold=symlog_threshold, &
         custom_yticks=custom_yticks, custom_ytick_labels=custom_ytick_labels, &
         view_min=view_y_min, view_max=view_y_max)

      do i = 1, nx
         tick_x = pa_left + xpos(i)/SVG_PT_PER_PX
         write (elem, '(A,F0.3,A,F0.3,A,F0.3,A,F0.3,A)') &
            '<line x1="', tick_x, '" y1="', pa_bottom, &
            '" x2="', tick_x, '" y2="', pa_bottom + 5.0_wp, '" stroke="black"/>'
         svg_content = svg_content//trim(elem)//new_line('a')
         write (elem, '(A,F0.3,A,F0.3,A)') &
            '<text x="', tick_x, '" y="', pa_bottom + 18.0_wp, &
            '" font-family="sans-serif" font-size="10" text-anchor="middle">'
         svg_content = svg_content//trim(elem)//svg_tick_text(xlab(i))// &
            '</text>'//new_line('a')
      end do

      do i = 1, ny
         tick_y = pa_bottom - ypos(i)/SVG_PT_PER_PX
         write (elem, '(A,F0.3,A,F0.3,A,F0.3,A,F0.3,A)') &
            '<line x1="', pa_left - 5.0_wp, '" y1="', tick_y, &
            '" x2="', pa_left, '" y2="', tick_y, '" stroke="black"/>'
         svg_content = svg_content//trim(elem)//new_line('a')
         write (elem, '(A,F0.3,A,F0.3,A)') &
            '<text x="', pa_left - 8.0_wp, '" y="', tick_y + 4.0_wp, &
            '" font-family="sans-serif" font-size="10" text-anchor="end">'
         svg_content = svg_content//trim(elem)//svg_tick_text(ylab(i))// &
            '</text>'//new_line('a')
      end do
   end subroutine svg_draw_ticks

   function svg_tick_text(label) result(text)
      !! SVG markup of a tick label: `$10^{k}$` becomes 10 with a raised k,
      !! and other labels are escaped for XML.
      character(len=*), intent(in) :: label
      character(len=:), allocatable :: text
      character(len=:), allocatable :: s
      integer :: caret, close_brace, open_brace

      s = trim(adjustl(label))
      if (len(s) >= 2) then
         if (s(1:1) == '$' .and. s(len(s):len(s)) == '$') s = s(2:len(s) - 1)
      end if
      caret = index(s, '^')
      if (caret > 1) then
         open_brace = caret + 1
         close_brace = len(s) + 1
         if (open_brace <= len(s)) then
            if (s(open_brace:open_brace) == '{') then
               close_brace = index(s(open_brace:), '}') + open_brace - 1
               if (close_brace < open_brace) close_brace = len(s) + 1
               open_brace = open_brace + 1
            end if
         end if
         text = times_sign(xml_escape(s(1:caret - 1)))//'<tspan baseline-shift="super" '// &
            'font-size="7">'//xml_escape(s(open_brace:close_brace - 1))//'</tspan>'
      else
         text = times_sign(xml_escape(s))
      end if
   end function svg_tick_text

   pure function times_sign(s) result(out)
      !! Replaces the mathtext command \\times by the multiplication sign.
      character(len=*), intent(in) :: s
      character(len=:), allocatable :: out
      integer :: k

      out = s
      k = index(out, achar(92)//'times')
      if (k > 0) out = out(1:k - 1)//'&#215;'//out(k + 6:)
   end function times_sign

   pure function xml_escape(s) result(out)
      character(len=*), intent(in) :: s
      character(len=:), allocatable :: out
      integer :: i

      out = ''
      do i = 1, len(s)
         select case (s(i:i))
         case ('<'); out = out//'&lt;'
         case ('>'); out = out//'&gt;'
         case ('&'); out = out//'&amp;'
         case default; out = out//s(i:i)
         end select
      end do
   end function xml_escape

end module fortplot_svg_axes
