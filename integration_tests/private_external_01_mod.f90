! An external procedure that has the name of a PRIVATE entity of a module
! earlier in the same file is a global procedure: it can be called from the
! module, from this file and from other files (private_external_01.f90).
module private_external_01_m
implicit none
private
public :: call_add_one, call_double_it, call_own
private :: private_external_add_one, private_external_shared
external :: private_external_add_one
interface
    subroutine private_external_double_it(x)
    integer, intent(inout) :: x
    end subroutine
end interface
private :: private_external_double_it
contains
subroutine call_add_one(x)
integer, intent(inout) :: x
call private_external_add_one(x)
end subroutine
subroutine call_double_it(x)
integer, intent(inout) :: x
call private_external_double_it(x)
end subroutine
! not the external function of this name
integer function private_external_shared(x)
integer, intent(in) :: x
private_external_shared = x + 1000
end function
integer function call_own(x)
integer, intent(in) :: x
call_own = private_external_shared(x)
end function
end module

subroutine private_external_add_one(x)
implicit none
integer, intent(inout) :: x
x = x + 1
end subroutine

subroutine private_external_double_it(x)
implicit none
integer, intent(inout) :: x
x = 2*x
end subroutine

integer function private_external_shared(x)
implicit none
integer, intent(in) :: x
private_external_shared = x + 5
end function
