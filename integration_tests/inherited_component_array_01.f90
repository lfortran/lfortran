! Pointer and ASSOCIATE to an inherited component of an array of an
! extended type, through TYPE and CLASS arrays
module inherited_component_array_01_m
implicit none
type :: base
    integer :: v = 0
    real :: level = 0
end type
type, extends(base) :: child
    real :: extra = 0
end type
type, extends(child) :: grandchild
    integer :: depth = 0
end type
contains
    subroutine check_class(gs)
        class(child), target :: gs(:)
        real, pointer :: lv(:), ev(:)
        lv => gs%level
        if (any(lv /= [0.5, 1.5, 2.5])) error stop 1
        ev => gs%extra
        if (any(ev /= [10.0, 20.0, 30.0])) error stop 2
        associate (a => gs%v)
            if (any(a /= [1, 2, 3])) error stop 3
        end associate
    end subroutine
end module

program inherited_component_array_01
use inherited_component_array_01_m
implicit none
type(child), target :: ea(3)
type(grandchild), target :: ga(3)
integer, pointer :: ip(:)
real, pointer :: lv(:)
integer :: k
ea%v = [1, 2, 3]
ip => ea%v
if (size(ip) /= 3 .or. ip(3) /= 3) error stop 4
do k = 1, 3
    ea(k)%level = k - 0.5
    ea(k)%extra = 10 * k
    ga(k)%v = k
    ga(k)%level = k - 0.5
    ga(k)%extra = 10 * k
    ga(k)%depth = -k
end do
lv => ea%level
if (any(lv /= [0.5, 1.5, 2.5])) error stop 5
lv => ga%level
if (any(lv /= [0.5, 1.5, 2.5])) error stop 6
ip => ga%v
if (any(ip /= [1, 2, 3])) error stop 7
associate (a => ga%extra)
    if (any(a /= [10.0, 20.0, 30.0])) error stop 8
end associate
call check_class(ea)
print *, "OK"
end program
