! Initial values of arrays in the main program and saved local arrays:
! small arrays (<= 1 MB) use static data without duplicate globals, while
! large arrays (> 1 MB) stay in .bss and initialize at runtime (#21471).
module data_program_array_01_mod
implicit none
contains

    subroutine bump(v, by)
        integer, intent(inout) :: v(:)
        integer, intent(in) :: by
        v = v + by
    end subroutine

    subroutine check_saved_large(call_no)
        integer, intent(in) :: call_no
        integer, parameter :: m = 300000
        real(8) :: s_sparse(m)
        integer :: s_ones(m)
        integer :: s_runs(m)
        data s_sparse(3) /7d0/
        data s_ones /m*1/
        data s_runs /100000*1, 200000*2/

        if (call_no == 1) then
            if (s_sparse(3) /= 7d0 .or. s_sparse(1) /= 0d0 .or. s_sparse(m) /= 0d0) error stop 101
            if (s_ones(1) /= 1 .or. s_ones(m) /= 1) error stop 102
            if (s_runs(1) /= 1 .or. s_runs(100000) /= 1 .or. &
                s_runs(100001) /= 2 .or. s_runs(m) /= 2) error stop 103
            s_sparse(3) = 42d0
            s_ones(150000) = 99
            s_runs(1) = -5
        else
            if (s_sparse(3) /= 42d0 .or. s_sparse(1) /= 0d0) error stop 104
            if (s_ones(150000) /= 99 .or. s_ones(1) /= 1) error stop 105
            if (s_runs(1) /= -5 .or. s_runs(m) /= 2) error stop 106
        end if
    end subroutine

end module

program data_program_array_01
use data_program_array_01_mod, only: bump, check_saved_large
implicit none
integer, parameter :: n = 300000
integer :: i, step
integer :: ones(n)
integer :: zeros(n)
integer :: runs(n)
real(8) :: sparse(n)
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
data zeros /n*0/
data runs /100000*1, 200000*2/
data sparse(3) /7d0/
data sparse(10:12) /10d0, 20d0, 30d0/
data (sparse(i), i=20,22) /3*5d0/
data cube /24000*2.5/
data table /1d0, 2d0, 3d0, 4d0, 5d0, 6d0/
data z /(1.0, -1.0), 2*(0.5, 4.0)/
data flags /.true., 2*.false., .true./
data shared /7, 8, 9, 10/

if (sum(ones) /= n) error stop 1
if (any(zeros /= 0)) error stop 2
if (runs(1) /= 1 .or. runs(100000) /= 1 .or. runs(100001) /= 2 .or. runs(n) /= 2) error stop 3
if (sparse(3) /= 7d0 .or. sparse(1) /= 0d0 .or. sparse(n) /= 0d0) error stop 4
if (any(sparse(10:12) /= [10d0, 20d0, 30d0])) error stop 5
if (any(sparse(20:22) /= [5d0, 5d0, 5d0])) error stop 6
if (any(cube /= 2.5)) error stop 7
do i = 1, 3
    if (table(1, i) /= 2*i - 1 .or. table(2, i) /= 2*i) error stop 8
end do
if (z(1) /= (1.0, -1.0) .or. z(2) /= z(3) .or. z(3) /= (0.5, 4.0)) error stop 9
if (.not. flags(1) .or. flags(2) .or. flags(3) .or. .not. flags(4)) error stop 10
if (any(wide /= [10_8, 20_8, 3000000000_8])) error stop 11
if (any(overlay /= [7, 8, 9, 10])) error stop 12

! The arrays are ordinary variables: they can be changed directly, through an
! argument, through a pointer and by an internal procedure.
ones(n) = 5
call bump(ones, 1)
if (ones(1) /= 2 .or. ones(n) /= 6) error stop 13
p => seen
p(2) = 20
do step = 1, 2
    call change()
end do
if (any(seen /= [3, 20, 3, 4, 5])) error stop 14
if (cube(20, 30, 40) /= 4.5 .or. cube(1, 1, 1) /= 2.5) error stop 15

call check_saved_large(1)
call check_saved_large(2)

contains

    subroutine change()
        seen(1) = seen(1) + 1
        cube(20, 30, 40) = cube(20, 30, 40) + 1.0
    end subroutine

end program
