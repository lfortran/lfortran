module separate_compilation_85_b
use separate_compilation_85_a, only: n
implicit none
contains
    ! Needs a getter of `n`, which the modfile stores
    subroutine scale(x)
    real, intent(inout) :: x(n)
    x = 2.0*x
    end subroutine
end module

! Needs an implementation of `modulo`
subroutine separate_compilation_85_wrap(i, j, k)
implicit none
integer, intent(in) :: i, j
integer, intent(out) :: k
k = modulo(i, j)
end subroutine
