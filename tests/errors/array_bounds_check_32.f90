module array_bounds_check_32_m
    implicit none
contains
    subroutine s(x, i)
        real, intent(in) :: x(*)
        integer, intent(in) :: i
        ! i = 0 is below the lower bound 1 of the assumed-size dimension
        print *, x(i)
    end subroutine
end module

program array_bounds_check_32
    use array_bounds_check_32_m
    implicit none
    real :: a(0:3) = [7.0, 1.0, 2.0, 3.0]
    integer :: k
    k = 0
    call s(a(1:3), k)
end program
