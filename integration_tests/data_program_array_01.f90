! Initial values of large arrays of the main program: the compiler must not
! create one assignment per element (#21471).
module data_program_array_01_mod
implicit none
contains

    subroutine bump(v, by)
        integer, intent(inout) :: v(:)
        integer, intent(in) :: by
        v = v + by
    end subroutine

end module

program data_program_array_01
use data_program_array_01_mod, only: bump
implicit none
integer, parameter :: n = 2000000
integer :: i, step
integer :: ones(n)
real :: cube(20, 30, 40)
double precision :: table(2, 3)
complex :: z(3)
logical :: flags(4)
integer(8) :: wide(3) = [10_8, 20_8, 3000000000_8]
integer, target :: seen(5) = [1, 2, 3, 4, 5]
integer, pointer :: p(:)
integer :: shared(4), overlay(4)
equivalence (shared, overlay)
data ones /n*1/
data cube /24000*2.5/
data table /1d0, 2d0, 3d0, 4d0, 5d0, 6d0/
data z /(1.0, -1.0), 2*(0.5, 4.0)/
data flags /.true., 2*.false., .true./
data shared /7, 8, 9, 10/

if (sum(ones) /= n) error stop 1
if (any(cube /= 2.5)) error stop 2
do i = 1, 3
    if (table(1, i) /= 2*i - 1 .or. table(2, i) /= 2*i) error stop 3
end do
if (z(1) /= (1.0, -1.0) .or. z(2) /= z(3) .or. z(3) /= (0.5, 4.0)) error stop 4
if (.not. flags(1) .or. flags(2) .or. flags(3) .or. .not. flags(4)) error stop 5
if (any(wide /= [10_8, 20_8, 3000000000_8])) error stop 6
if (any(overlay /= [7, 8, 9, 10])) error stop 7

! The arrays are ordinary variables: they can be changed directly, through an
! argument, through a pointer and by an internal procedure.
ones(n) = 5
call bump(ones, 1)
if (ones(1) /= 2 .or. ones(n) /= 6) error stop 8
p => seen
p(2) = 20
do step = 1, 2
    call change()
end do
if (any(seen /= [3, 20, 3, 4, 5])) error stop 9
if (cube(20, 30, 40) /= 4.5 .or. cube(1, 1, 1) /= 2.5) error stop 10

contains

    subroutine change()
        seen(1) = seen(1) + 1
        cube(20, 30, 40) = cube(20, 30, 40) + 1.0
    end subroutine

end program
