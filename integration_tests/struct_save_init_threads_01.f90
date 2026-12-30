! The constant initial value of a saved structure is static data: threads that
! call a procedure for the first time at the same time all see it.
module struct_save_init_threads_01_mod
implicit none
integer, parameter :: n = 20000
type :: table
    integer :: k(n)
    real(8) :: x
end type
contains

subroutine check_1(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(1, 2d0)
    if (any(v%k /= 1) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_2(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(2, 2d0)
    if (any(v%k /= 2) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_3(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(3, 2d0)
    if (any(v%k /= 3) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_4(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(4, 2d0)
    if (any(v%k /= 4) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_5(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(5, 2d0)
    if (any(v%k /= 5) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_6(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(6, 2d0)
    if (any(v%k /= 6) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_7(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(7, 2d0)
    if (any(v%k /= 7) .or. v%x /= 2d0) bad = bad + 1
end subroutine

subroutine check_8(bad)
    integer, intent(inout) :: bad
    type(table), save :: v = table(8, 2d0)
    if (any(v%k /= 8) .or. v%x /= 2d0) bad = bad + 1
end subroutine
end module

program struct_save_init_threads_01
use struct_save_init_threads_01_mod
implicit none
integer :: bad
bad = 0
!$omp parallel num_threads(4) reduction(+:bad)
call check_1(bad)
!$omp barrier
call check_2(bad)
!$omp barrier
call check_3(bad)
!$omp barrier
call check_4(bad)
!$omp barrier
call check_5(bad)
!$omp barrier
call check_6(bad)
!$omp barrier
call check_7(bad)
!$omp barrier
call check_8(bad)
!$omp end parallel
if (bad /= 0) error stop
end program
