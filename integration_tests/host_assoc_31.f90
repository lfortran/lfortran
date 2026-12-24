! As host_assoc_30, under IMPLICIT NONE: a bound that uses a dummy argument
! before its type declaration is an extension, and must not use the variable
! of the host with the same name. For other names that are declared later, the
! entity of the host gives the type of the variable of an implied DO loop and
! the bound of an array.
program host_assoc_31
    implicit none
    integer :: n, i
    real :: w(3, 3)
    n = 2
    w = 1.0
    call scale(w, 3)
    if (any(w /= 4.0)) error stop 1
    call check_kind(w, 3_8)
    if (size(row(3)) /= 3) error stop 2
    call check_implied_do(w, 3)
    call check_later_constant()
    if (n /= 2) error stop 3
    print *, "ok"
contains
    subroutine scale(a, n)
        real, intent(inout) :: a(n, n)
        integer, intent(in) :: n
        integer :: j
        if (size(a) /= 9) error stop 4
        do j = 1, n
            a(:, j) = 4*a(:, j)
        end do
    end subroutine

    subroutine check_kind(a, n)
        real, intent(in) :: a(n, n)
        integer(8), intent(in) :: n
        if (size(a) /= 9) error stop 5
    end subroutine

    subroutine check_implied_do(a, n)
        integer, parameter :: squares(3) = [(i*i, i = 1, 3)]
        real, intent(in) :: a(n, n)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            if (squares(i) /= i**2) error stop 6
        end do
        if (size(a) /= 9) error stop 7
    end subroutine

    subroutine check_later_constant()
        integer :: b(n)
        integer, parameter :: n = 5
        if (size(b) /= 2 .or. n /= 5) error stop 8
    end subroutine

    function row(n)
        real :: row(n)
        integer, intent(in) :: n
        row = 1.0
    end function
end program
