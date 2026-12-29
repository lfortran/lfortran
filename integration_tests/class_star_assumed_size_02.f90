module class_star_assumed_size_02_mod
! An assumed-size CLASS(*) dummy of rank 1 has all elements of an actual
! argument of a higher rank, also when it is passed on whole. All actual
! arguments here have the elements 1, 2, 3, ... in array element order.
implicit none
contains

    subroutine star(x, n)
        class(*), intent(in) :: x(*)
        integer, intent(in) :: n
        integer :: i
        select type (x)
        type is (integer)
            if (any([(x(i) /= i, i = 1, n)])) error stop 1
        class default
            error stop 2
        end select
        call vector(x, n)
        call matrix(x, n/2)
        call star_again(x, n)
        call columns(x, n)
        call vector(x(1:n), n)
    end subroutine

    subroutine star_again(x, n)
        class(*), intent(in) :: x(*)
        integer, intent(in) :: n
        call vector(x, n)
        call matrix(x, n/2)
    end subroutine

    subroutine columns(x, n)
        class(*), intent(in) :: x(2, *)
        integer, intent(in) :: n
        call vector(x, n)
        call matrix(x(:, 1:n/2), n/2)
    end subroutine

    ! Passes x on with its full size, but only the first elements are used.
    subroutine columns_begin(x, n)
        class(*), intent(in) :: x(2, *)
        integer, intent(in) :: n
        call matrix_begin(x, n/2)
    end subroutine

    subroutine matrix_begin(y, n)
        integer, intent(in) :: n
        class(*), intent(in) :: y(2, n)
        if (size(y) /= 2*n) error stop 14
        select type (y)
        type is (integer)
            if (y(1, 1) /= 1 .or. y(2, 1) /= 2) error stop 15
        class default
            error stop 16
        end select
    end subroutine

    subroutine star_bounds(x, n)
        class(*), intent(inout), optional :: x(0:*)
        integer, intent(in) :: n
        if (.not. present(x)) then
            if (n /= 0) error stop 3
            return
        end if
        if (lbound(x, 1) /= 0) error stop 4
        select type (x)
        type is (integer)
            if (x(0) /= 1 .or. x(n - 1) /= n) error stop 5
            x(n - 1) = -x(n - 1)
            x(n - 1) = -x(n - 1)
        class default
            error stop 6
        end select
        call vector(x, n)
        call matrix(x, n/2)
    end subroutine

    ! An assumed-shape dummy of rank 1 has the extent and the stride of the
    ! actual argument.
    subroutine shape(x, n)
        class(*), intent(in) :: x(:)
        integer, intent(in) :: n
        if (size(x) /= n) error stop 7
        select type (x)
        type is (integer)
            if (x(1) /= 1 .or. x(n) /= n) error stop 8
        class default
            error stop 9
        end select
        call vector(x, n)
    end subroutine

    subroutine vector(y, n)
        integer, intent(in) :: n
        class(*), intent(in) :: y(n)
        integer :: i
        select type (y)
        type is (integer)
            if (any([(y(i) /= i, i = 1, n)])) error stop 10
        class default
            error stop 11
        end select
    end subroutine

    subroutine matrix(y, n)
        integer, intent(in) :: n
        class(*), intent(in) :: y(2, n)
        integer :: j
        select type (y)
        type is (integer)
            if (any([(y(1, j) /= 2*j - 1 .or. y(2, j) /= 2*j, j = 1, n)])) &
                error stop 12
        class default
            error stop 13
        end select
    end subroutine
end module

program class_star_assumed_size_02
use class_star_assumed_size_02_mod
implicit none
integer :: a(12), b(3, 4), c(2, 3, 2), d(3, 3, 4), e(6, 4), i
class(*), allocatable :: w(:, :)
class(*), pointer :: p(:, :)
integer, target :: t(4, 3)
a = [(i, i = 1, 12)]
b = reshape(a, [3, 4])
c = reshape(a, [2, 3, 2])
t = reshape(a, [4, 3])
allocate(w(6, 2), source=reshape(a, [6, 2]))
p => t

call star(a, 12)
call star(b, 12)
call star(b(:, 1:2), 6)
call star(c, 12)
call star(t, 12)
call star(w, 12)
call star(p, 12)

! Evenly spaced elements
d = 0
d(2, :, :) = b
call star(d(2, :, :), 12)

! The elements of e(1:4, :) are not evenly spaced, but the first 4 are. Only
! those are used here.
e = 0
e(1:4, 1) = [1, 2, 3, 4]
call star(e(1:4, :), 4)
call columns(e(1:4, :), 4)
call columns_begin(e(1:4, :), 8)

call star_bounds(a, 12)
call star_bounds(b, 12)
call star_bounds(c, 12)
call star_bounds(w, 12)
call star_bounds(p, 12)
call star_bounds(n=0)

call shape(a, 12)
call shape(b(:, 1), 3)
call shape(d(2, :, 1), 3)
e = 0
e(2, :) = [1, 2, 3, 4]
call shape(e(2, :), 4)
print *, "ok"
end program
