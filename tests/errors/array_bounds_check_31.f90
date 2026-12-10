module array_bounds_check_31_m
    implicit none
contains
    subroutine s(x, i, j)
        real, intent(in) :: x(3, *)
        integer, intent(in) :: i, j
        ! i = 4 is above the upper bound 3 of the first dimension
        print *, x(i, j)
    end subroutine
end module

program array_bounds_check_31
    use array_bounds_check_31_m
    implicit none
    real :: a(3, 2) = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [3, 2])
    integer :: i, j
    i = 4
    j = 1
    call s(a, i, j)
end program
