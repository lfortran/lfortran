module array_bounds_check_36_m
    implicit none
    type :: t
        integer :: v
    end type
contains
    subroutine s(x, i)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: i
        ! i = 0 is below the lower bound 1 of the assumed-size dimension
        print *, x(i)%v
    end subroutine
end module

program array_bounds_check_36
    use array_bounds_check_36_m
    implicit none
    type(t) :: a(3)
    integer :: k
    a%v = [1, 2, 3]
    k = 0
    call s(a, k)
end program
