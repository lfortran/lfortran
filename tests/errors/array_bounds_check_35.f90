module array_bounds_check_35_m
    implicit none
contains
    subroutine s(x, i) bind(c)
        integer, intent(in) :: x(2, *)
        integer, value :: i
        ! i = 3 is above the upper bound 2 of the first dimension
        print *, x(i, 1)
    end subroutine
end module

program array_bounds_check_35
    use array_bounds_check_35_m
    implicit none
    integer :: a(2, 2) = 5
    call s(a, 3)
end program
