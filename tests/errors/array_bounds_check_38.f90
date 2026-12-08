module array_bounds_check_38_m
    implicit none
contains
    subroutine s(x, k)
        integer, intent(in) :: x(3000000000_8:*)
        integer(8), intent(in) :: k
        ! k = -3000000000 is below the 64-bit lower bound 3000000000
        print *, x(k)
    end subroutine
end module

program array_bounds_check_38
    use array_bounds_check_38_m
    implicit none
    integer :: a(3) = [1, 2, 3]
    integer(8) :: k
    k = -3000000000_8
    call s(a, k)
end program
