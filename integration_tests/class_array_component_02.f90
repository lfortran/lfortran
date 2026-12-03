! Pointer and ASSOCIATE to a component of a CLASS array whose dynamic type
! is an extension: consecutive elements are a dynamic-type size apart
module class_array_component_02_m
implicit none
type :: gauge
    integer :: tag
    real :: level
end type
type, extends(gauge) :: big_gauge
    real(8) :: extra(3)
end type
contains
    subroutine check(gs, expect)
        class(gauge), target :: gs(:)
        real, intent(in) :: expect(:)
        real, pointer :: lv(:)
        lv => gs%level
        if (size(lv) /= size(expect)) error stop 1
        if (any(lv /= expect)) error stop 2
        associate (a => gs%tag)
            if (any(a /= [1, 2, 3])) error stop 3
        end associate
        lv(2) = 42.0
        if (gs(2)%level /= 42.0) error stop 4
    end subroutine
end module

program class_array_component_02
use class_array_component_02_m
implicit none
type(big_gauge), target :: b(3)
class(gauge), allocatable, target :: c(:)
integer :: k
do k = 1, 3
    b(k)%tag = k
    b(k)%level = k - 0.5
    b(k)%extra = -1
end do
call check(b, [0.5, 1.5, 2.5])
if (b(2)%level /= 42.0) error stop 5
if (any(b(1)%extra /= -1)) error stop 6
allocate(big_gauge :: c(3))
do k = 1, 3
    c(k)%tag = k
    c(k)%level = k + 0.25
end do
call check(c, [1.25, 2.25, 3.25])
print *, "OK"
end program
