module class_star_assumed_size_01_mod
! The elements of an assumed-size CLASS(*) dummy of rank 2 or 3 follow the
! declared extents, whatever the shape of the actual argument is. All actual
! arguments here have the elements 1, 2, 3, ... in array element order.
implicit none
contains

    subroutine rank2(x, n)
        class(*), intent(inout) :: x(2, *)
        integer, intent(in) :: n
        integer :: i, j
        if (size(x, 1) /= 2) error stop 1
        select type (x)
        type is (integer)
            do j = 1, n/2
                do i = 1, 2
                    if (x(i, j) /= i + 2*(j - 1)) error stop 2
                end do
            end do
            if (sum(x(:, 2:3)) /= 18) error stop 3
            x(2, 3) = -x(2, 3)
            x(2, 3) = -x(2, 3)
        class default
            error stop 4
        end select
        call matrix(x, n/2, 1)
        call matrix(x(:, 1:2), 2, 1)
        call matrix(x(:, 2:3), 2, 3)
        call vector(x(:, 3), 2, 5)
        call rank2_again(x, n)
    end subroutine

    subroutine rank2_again(x, n)
        class(*), intent(inout) :: x(2, *)
        integer, intent(in) :: n
        call matrix(x, n/2, 1)
        call matrix(x(:, 2:n/2), n/2 - 1, 3)
    end subroutine

    ! Lower bounds, and a shape that differs from that of rank2.
    subroutine rank2_bounds(x, n)
        class(*), intent(inout) :: x(0:2, -1:*)
        integer, intent(in) :: n
        select type (x)
        type is (integer)
            if (x(0, -1) /= 1 .or. x(2, -1) /= 3) error stop 5
            if (x(0, 0) /= 4 .or. x(1, 1) /= 8) error stop 6
        class default
            error stop 7
        end select
        call rank2(x, n)
    end subroutine

    subroutine rank3(x, n)
        class(*), intent(inout), optional :: x(2, 2, *)
        integer, intent(in) :: n
        if (.not. present(x)) then
            if (n /= 0) error stop 8
            return
        end if
        select type (x)
        type is (integer)
            if (x(2, 1, 1) /= 2 .or. x(1, 2, 1) /= 3) error stop 9
            if (x(1, 1, 2) /= 5 .or. x(2, 2, 3) /= 12) error stop 10
        class default
            error stop 11
        end select
        call matrix(x(:, :, 2), 2, 5)
        call matrix(x, n/2, 1)
        call rank2(x, n)
    end subroutine

    subroutine matrix(y, n, first)
        integer, intent(in) :: n, first
        class(*), intent(in) :: y(2, n)
        integer :: i, j
        select type (y)
        type is (integer)
            do j = 1, n
                do i = 1, 2
                    if (y(i, j) /= first + i - 1 + 2*(j - 1)) error stop 12
                end do
            end do
        class default
            error stop 13
        end select
    end subroutine

    subroutine vector(y, n, first)
        integer, intent(in) :: n, first
        class(*), intent(in) :: y(n)
        integer :: i
        select type (y)
        type is (integer)
            do i = 1, n
                if (y(i) /= first + i - 1) error stop 14
            end do
        class default
            error stop 15
        end select
    end subroutine
end module

program class_star_assumed_size_01
use class_star_assumed_size_01_mod
implicit none
integer :: a(12), b(2, 6), c(3, 4), d(2, 3, 2), i
class(*), allocatable :: w(:), m(:, :)
a = [(i, i = 1, 12)]
b = reshape(a, [2, 6])
c = reshape(a, [3, 4])
d = reshape(a, [2, 3, 2])
allocate(w(12), source=a)
allocate(m(4, 3), source=reshape(a, [4, 3]))

call rank2(a, 12)
call rank2(b, 12)
call rank2(c, 12)
call rank2(d, 12)
call rank2(w, 12)
call rank2(m, 12)
call rank2(a(1:7), 6)

call rank2_bounds(a, 12)
call rank2_bounds(b, 12)
call rank2_bounds(c, 12)
call rank2_bounds(m, 12)

call rank3(a, 12)
call rank3(b, 12)
call rank3(c, 12)
call rank3(d, 12)
call rank3(w, 12)
call rank3(m, 12)
call rank3(n=0)
print *, "ok"
end program
