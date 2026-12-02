! Pointer and ASSOCIATE to a component of a polymorphic (CLASS) array
module class_array_component_01_m
implicit none
type :: gauge
    integer :: tag
    real :: level
    character(len=3) :: label  ! read per element only: a pointer to it is not supported yet (#17247)
end type
contains
    subroutine check_assumed(gs)
        class(gauge), target :: gs(:)
        real, pointer :: lv(:)
        integer, pointer :: tv(:)
        lv => gs%level
        if (size(lv) /= 3) error stop 1
        if (any(lv /= [0.5, 1.5, 2.5])) error stop 2
        tv => gs%tag
        if (any(tv /= [1, 2, 3])) error stop 3
        if (gs(2)%label /= "g02") error stop 4
        associate (a => gs%level)
            if (size(a) /= 3) error stop 5
            if (any(a /= [0.5, 1.5, 2.5])) error stop 6
        end associate
        lv(2) = 7.5
        if (gs(2)%level /= 7.5) error stop 7
        lv(2) = 1.5
    end subroutine

    subroutine check_explicit(gs, n)
        integer, intent(in) :: n
        class(gauge), target :: gs(n)
        real, pointer :: lv(:)
        lv => gs%level
        if (size(lv) /= n) error stop 8
        if (any(lv /= [0.5, 1.5, 2.5])) error stop 9
    end subroutine

    subroutine check_star(x)
        class(*), target :: x(:)
        real, pointer :: lv(:)
        select type (x)
        class is (gauge)
            lv => x%level
            if (any(lv /= [0.5, 1.5, 2.5])) error stop 10
        class default
            error stop 11
        end select
    end subroutine
end module

program class_array_component_01
use class_array_component_01_m
implicit none
type(gauge), target :: tanks(3)
class(gauge), pointer :: gp(:)
class(gauge), allocatable, target :: ga(:)
real, pointer :: lv(:)
integer :: k
do k = 1, 3
    tanks(k)%tag = k
    tanks(k)%level = k - 0.5
    write(tanks(k)%label, '(a,i2.2)') "g", k
end do
call check_assumed(tanks)
call check_explicit(tanks, 3)
call check_star(tanks)

allocate(gauge :: gp(3))
do k = 1, 3
    gp(k)%tag = k
    gp(k)%level = k - 0.5
end do
lv => gp%level
if (any(lv /= [0.5, 1.5, 2.5])) error stop 12
deallocate(gp)

allocate(ga, source=tanks)
lv => ga%level
if (any(lv /= [0.5, 1.5, 2.5])) error stop 13
associate (t => ga%tag)
    if (any(t /= [1, 2, 3])) error stop 14
end associate
print *, "OK"
end program
