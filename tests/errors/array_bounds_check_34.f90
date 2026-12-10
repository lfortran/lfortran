module array_bounds_check_34_m
    implicit none
contains
    subroutine s(x, k)
        integer, intent(inout) :: x(2, 0:*)
        integer, intent(in) :: k
        ! k = -1 is below the lower bound 0 of the assumed-size dimension
        x(1, k) = 1
    end subroutine
end module

program array_bounds_check_34
    use array_bounds_check_34_m
    implicit none
    integer :: a(2, 3)
    integer :: k
    a = 0
    k = -1
    call s(a, k)
    print *, a
end program
