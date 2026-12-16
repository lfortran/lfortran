module array_bounds_check_35_m
    use iso_c_binding, only: c_int
    implicit none
contains
    subroutine s(x, i) bind(c)
        integer(c_int), intent(in) :: x(2, *)
        integer(c_int), value :: i
        ! i = 3 is above the upper bound 2 of the first dimension
        print *, x(i, 1)
    end subroutine
end module

program array_bounds_check_35
    use iso_c_binding, only: c_int
    use array_bounds_check_35_m
    implicit none
    integer(c_int) :: a(2, 2) = 5_c_int
    call s(a, 3_c_int)
end program
