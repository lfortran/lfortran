program private_external_01
use private_external_01_m, only: call_add_one, call_double_it, call_own
implicit none
interface
    subroutine private_external_add_one(x)
    integer, intent(inout) :: x
    end subroutine
    subroutine private_external_double_it(x)
    integer, intent(inout) :: x
    end subroutine
    integer function private_external_shared(x)
    integer, intent(in) :: x
    end function
end interface
integer :: i
i = 1
call call_add_one(i)
if (i /= 2) error stop 1
call private_external_add_one(i)
if (i /= 3) error stop 2
call call_double_it(i)
if (i /= 6) error stop 3
call private_external_double_it(i)
if (i /= 12) error stop 4
if (private_external_shared(i) /= 17) error stop 5
if (call_own(i) /= 1012) error stop 6
print *, i
end program
