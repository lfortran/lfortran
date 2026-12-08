! A second getter of `n` and implementation of `modulo`, in another object
! file
module separate_compilation_84_c
use separate_compilation_84_a, only: n
implicit none
contains
    subroutine shift(x)
    real, intent(inout) :: x(n)
    x = x + 1.0
    end subroutine
end module

subroutine separate_compilation_84_wrap_c(i, j, k)
implicit none
integer, intent(in) :: i, j
integer, intent(out) :: k
k = modulo(i, j) + 1
end subroutine
