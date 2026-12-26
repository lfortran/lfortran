module procedure_pointer_implicit_arg_02_mod
! Procedure pointers with an explicit interface passed to procedure pointer
! dummies with an implicit interface and a declared type. The program is valid
! (F2018 15.5.2.9 p2 and p5), but gfortran rejects it
implicit none
contains

    subroutine apply(f, x, y)
        procedure(real), pointer, intent(in) :: f
        real, intent(in) :: x
        real, intent(out) :: y
        y = f(x)
    end subroutine

    subroutine apply_explicit(f, x, y)
        procedure(half), pointer, intent(in) :: f
        real, intent(in) :: x
        real, intent(out) :: y
        y = f(x)
    end subroutine

    subroutine change(f)
        procedure(real), pointer, intent(inout) :: f
        f => twice
    end subroutine

    real function half(x)
        real, intent(in) :: x
        half = x/2
    end function

    real function twice(x)
        real, intent(in) :: x
        twice = 2*x
    end function

end module

program procedure_pointer_implicit_arg_02
use procedure_pointer_implicit_arg_02_mod
implicit none
procedure(half), pointer :: p
procedure(real), pointer :: q
real :: y

p => half
call apply(p, 3.0, y)
if (abs(y - 1.5) > 1e-6) error stop 1
call change(p)
if (abs(p(3.0) - 6.0) > 1e-6) error stop 2
q => half
call apply_explicit(q, 5.0, y)
if (abs(y - 2.5) > 1e-6) error stop 3
end program
