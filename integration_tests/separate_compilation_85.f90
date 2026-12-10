! Compiling a source again gives the same modfile and object file, so the
! units compiled against the modfiles of an earlier compilation still
! compile and link (#17332). separate_compilation_85.cmake compiles these
! sources twice.
program separate_compilation_85
use separate_compilation_85_c, only: scale_twice
implicit none
interface
    subroutine separate_compilation_85_wrap(i, j, k)
    integer, intent(in) :: i, j
    integer, intent(out) :: k
    end subroutine
end interface
real :: x(4)
integer :: k
x = 1.0
call scale_twice(x)
if (any(abs(x - 4.0) > 1e-6)) error stop
call separate_compilation_85_wrap(-7, 3, k)
if (k /= 2) error stop
print *, x, k
end program
