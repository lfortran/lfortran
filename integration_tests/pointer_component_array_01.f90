! A pointer to a component of an array of derived type keeps a valid
! descriptor after the procedure that set it returns, and a pointer
! component pointing to it is not freed at the end.
module pointer_component_array_01_m
implicit none
type :: box
    real :: w
    real :: h
end type
type :: view_t
    real, pointer :: v(:) => null()
end type
type(box), target :: boxes(3)
contains
subroutine heights(view)
    real, pointer, intent(out) :: view(:)
    view => boxes%h
end subroutine
subroutine busy()
    integer :: scratch(64), i
    do i = 1, 64
        scratch(i) = -i
    end do
    if (sum(scratch) > 0) print *, scratch(1)
end subroutine
end module

program pointer_component_array_01
use pointer_component_array_01_m
implicit none
real, pointer :: hv(:)
type(view_t) :: vw
boxes = [box(1.0, 10.0), box(2.0, 20.0), box(3.0, 30.0)]
call heights(hv)
call busy()
if (size(hv) /= 3) error stop 1
if (any(hv /= [10.0, 20.0, 30.0])) error stop 2
vw%v => boxes%w
if (size(vw%v) /= 3) error stop 3
if (any(vw%v /= [1.0, 2.0, 3.0])) error stop 4
print *, "OK"
end program
