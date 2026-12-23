module arrays_145_spec
    use arrays_145_defs, only: n, m
    implicit none
contains

    subroutine evaluate(x, y)
        real(8), intent(in) :: x(n)
        real(8), intent(out) :: y(m, n)
        integer :: i
        do i = 1, m
            y(i, :) = i*x
        end do
    end subroutine evaluate

end module arrays_145_spec
