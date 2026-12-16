module array_bounds_check_37_m
    implicit none
contains
    subroutine s(c, i)
        character(len=*), intent(in) :: c(*)
        integer, intent(in) :: i
        ! i = 0 is below the lower bound 1 of the assumed-size dimension
        print *, c(i)
    end subroutine
end module

program array_bounds_check_37
    use array_bounds_check_37_m
    implicit none
    character(len=2) :: cs(3) = ['ab', 'cd', 'ef']
    integer :: k
    k = 0
    call s(cs, k)
end program
