program first_plot
    use fortplot, only: wp, figure, plot, xlabel, ylabel, title, legend, savefig
    implicit none
    integer :: i
    real(wp) :: x(201)

    x = [(0.05_wp*real(i - 1, wp), i=1, size(x))]
    call figure()
    call plot(x, sin(x), label="sin(x)")
    call plot(x, cos(x), label="cos(x)", linestyle="--")
    call xlabel("x")
    call ylabel("y")
    call title("First plot")
    call legend()
    call savefig("first_plot.png")
end program first_plot
