! DATA gives a scalar pointer of a module its initial target (#22157).
module data_pointer_05_m
implicit none
integer, target, save :: first = 9, second = 5
real, target, save :: weight = 1.5
integer, pointer :: current, unset
real, pointer :: scale
data current, unset /first, null()/
data scale /weight/
contains
    subroutine advance(expected)
        integer, intent(in) :: expected
        if (current /= expected) error stop 1
        current => second
    end subroutine
end module

program data_pointer_05
use data_pointer_05_m
implicit none
if (.not. associated(current, first)) error stop 2
if (associated(unset)) error stop 3
if (.not. associated(scale, weight)) error stop 4
call advance(9)
call advance(5)
if (.not. associated(current, second)) error stop 5
if (abs(scale - 1.5) > 1e-6) error stop 6
end program
