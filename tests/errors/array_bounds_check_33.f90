module array_bounds_check_33_m
    implicit none
contains
    subroutine show(y)
        real, intent(in) :: y(*)
        print *, y(1)
    end subroutine

    subroutine s(x, i)
        real, intent(in) :: x(*)
        integer, intent(in) :: i
        ! The element x(0), which does not exist, is the actual argument
        call show(x(i))
    end subroutine
end module

program array_bounds_check_33
    use array_bounds_check_33_m
    implicit none
    real :: a(0:3) = [7.0, 1.0, 2.0, 3.0]
    integer :: k
    k = 0
    call s(a(1:3), k)
end program
