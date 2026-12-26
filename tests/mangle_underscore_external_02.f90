! With --mangle-underscore-external the external name of `f` is `f_`. A local
! symbol `f_` can be renamed only if its name is not used in namelist input
! and output.
module mangle_underscore_external_02_mod
implicit none
integer :: f_ = 3
end module

subroutine object()
implicit none
interface
    integer function f(n)
    integer, intent(in) :: n
    end function
end interface
integer :: f_, i
namelist /nl/ f_, i
f_ = f(1)
i = 2
write(*, nml=nl)
end subroutine

subroutine group()
implicit none
interface
    integer function f(n)
    integer, intent(in) :: n
    end function
end interface
integer :: i
namelist /f_/ i
i = f(1)
write(*, nml=f_)
end subroutine

subroutine used_object()
use mangle_underscore_external_02_mod, only: f_
implicit none
interface
    integer function f(n)
    integer, intent(in) :: n
    end function
end interface
integer :: i
namelist /nl/ f_, i
i = f(1)
write(*, nml=nl)
end subroutine
