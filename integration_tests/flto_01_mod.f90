module flto_01_mod
    implicit none
contains
    pure integer function square(x) result(r)
        integer, intent(in) :: x
        r = x * x
    end function square

    subroutine add_scaled(n, a, b, scale, out)
        integer, intent(in) :: n
        real(8), intent(in) :: a(n), b(n), scale
        real(8), intent(out) :: out(n)
        integer :: i
        do i = 1, n
            out(i) = a(i) + scale * b(i)
        end do
    end subroutine add_scaled
end module flto_01_mod
