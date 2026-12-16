! Verify that LBOUND and UBOUND evaluate their DIM argument strictly once
! (not labeled `gfortran` because GFortran evaluates the DIM argument 3 times).
program array_bound_17
    implicit none
    real :: b(6), mat(3, 5)
    integer :: ncalls, k

    b = 0.0
    mat = 0.0

    ncalls = 0
    call check_ubound_1d(b, ncalls, k)
    if (ncalls /= 1 .or. k /= 6) error stop 1

    ncalls = 0
    call check_lbound_1d(b, ncalls, k)
    if (ncalls /= 1 .or. k /= 1) error stop 2

    ncalls = 0
    call check_ubound_2d(mat, ncalls, k)
    if (ncalls /= 1 .or. k /= 5) error stop 3

    ncalls = 0
    call check_lbound_2d(mat, ncalls, k)
    if (ncalls /= 1 .or. k /= 1) error stop 4
contains
    integer function next_dim(cnt, d)
        integer, intent(inout) :: cnt
        integer, intent(in) :: d
        cnt = cnt + 1
        next_dim = d
    end function

    subroutine check_ubound_1d(arr, cnt, res)
        real, intent(in) :: arr(:)
        integer, intent(inout) :: cnt
        integer, intent(out) :: res
        res = ubound(arr, next_dim(cnt, 1))
    end subroutine

    subroutine check_lbound_1d(arr, cnt, res)
        real, intent(in) :: arr(:)
        integer, intent(inout) :: cnt
        integer, intent(out) :: res
        res = lbound(arr, next_dim(cnt, 1))
    end subroutine

    subroutine check_ubound_2d(arr, cnt, res)
        real, intent(in) :: arr(:, :)
        integer, intent(inout) :: cnt
        integer, intent(out) :: res
        res = ubound(arr, next_dim(cnt, 2))
    end subroutine

    subroutine check_lbound_2d(arr, cnt, res)
        real, intent(in) :: arr(:, :)
        integer, intent(inout) :: cnt
        integer, intent(out) :: res
        res = lbound(arr, next_dim(cnt, 2))
    end subroutine
end program
