! Fortran 2023 conditional expressions used as 1D and 2D array subscripts,
! ensuring low-precedence subscripts are parenthesized before lower-bound
! subtraction in the C++ backend.
!
! This test is not labelled `gfortran`, for the same reason as
! conditional_expr_01 to 10 (see integration_tests/CMakeLists.txt).
program conditional_expr_11
    implicit none
    real :: b(6), lb(-2:3), mat(3, 4)
    integer :: i, j
    logical :: flag

    do i = 1, 6
        b(i) = i * 10.0
    end do
    do i = -2, 3
        lb(i) = i * 100.0
    end do
    do j = 1, 4
        do i = 1, 3
            mat(i, j) = i + 10 * j
        end do
    end do

    flag = .true.
    if (b((flag ? 2 : 4)) /= 20.0) error stop 1
    if (lb((flag ? -1 : 2)) /= -100.0) error stop 2
    if (mat((flag ? 2 : 3), (flag ? 1 : 4)) /= 12.0) error stop 3

    flag = .false.
    if (b((flag ? 2 : 4)) /= 40.0) error stop 4
    if (lb((flag ? -1 : 2)) /= 200.0) error stop 5
    if (mat((flag ? 2 : 3), (flag ? 1 : 4)) /= 43.0) error stop 6
end program
