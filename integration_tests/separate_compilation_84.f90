! The symbols that the compiler generates in several object files, such as
! the getters of a module variable and the implementations of an intrinsic,
! link into one program (#17332)
program separate_compilation_84
use separate_compilation_84_b
use separate_compilation_84_c
implicit none
interface
    subroutine separate_compilation_84_wrap_b(i, j, k)
    integer, intent(in) :: i, j
    integer, intent(out) :: k
    end subroutine
    subroutine separate_compilation_84_wrap_c(i, j, k)
    integer, intent(in) :: i, j
    integer, intent(out) :: k
    end subroutine
end interface
real :: x(4)
integer :: k
x = 1.0
call scale(x)
call shift(x)
if (any(abs(x - 3.0) > 1e-6)) error stop
call separate_compilation_84_wrap_b(-7, 3, k)
if (k /= 2) error stop
call separate_compilation_84_wrap_c(-7, 4, k)
if (k /= 2) error stop
k = modulo(-5, 3)
if (k /= 1) error stop
print *, x, k
end program
