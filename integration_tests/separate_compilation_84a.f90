module separate_compilation_84_a
implicit none
integer :: n = 4
end module

! The getter of `n`, which the specification expression of `x` needs
module separate_compilation_84_b
use separate_compilation_84_a, only: n
implicit none
contains
    subroutine scale(x)
    real, intent(inout) :: x(n)
    x = 2.0*x
    end subroutine
end module

! The implementation of `modulo` is generated in this object file
subroutine separate_compilation_84_wrap_b(i, j, k)
implicit none
integer, intent(in) :: i, j
integer, intent(out) :: k
k = modulo(i, j)
end subroutine
