! A class(*), allocatable array function result assigned to a class(*)
! allocatable array keeps its dynamic type, and so does a class(*)
! allocatable array moved with move_alloc.
module class_star_array_result_01_m
implicit none
type :: t
    integer :: a = 0
end type
type :: holder
    class(*), allocatable :: v(:)
end type
contains
    function anys(k, n) result(r)
        integer, intent(in) :: k, n
        class(*), allocatable :: r(:)
        integer :: i
        allocate(integer :: r(n))
        select type (r)
        type is (integer)
            do i = 1, n
                r(i) = k + 100 * i
            end do
        end select
    end function

    function anyt(n) result(r)
        integer, intent(in) :: n
        class(*), allocatable :: r(:)
        allocate(t :: r(n))
        select type (r)
        type is (t)
            r%a = 5
        end select
    end function

    function any2(n) result(r)
        integer, intent(in) :: n
        class(*), allocatable :: r(:,:)
        allocate(real(8) :: r(n, n + 1))
        select type (r)
        type is (real(8))
            r = 2.5d0
        end select
    end function

    function anyc(n) result(r)
        integer, intent(in) :: n
        class(*), allocatable :: r(:)
        allocate(character(len=3) :: r(n))
        select type (r)
        type is (character(len=*))
            r = 'abc'
        end select
    end function

    subroutine sub_out(x)
        class(*), allocatable, intent(out) :: x(:)
        x = anys(4, 3)
    end subroutine

    ! 0 if x is an integer array of n elements with x(i) = k + 100*i.
    integer function check_int(x, n, k) result(c)
        class(*), intent(in) :: x(:)
        integer, intent(in) :: n, k
        integer :: i
        c = 0
        if (size(x) /= n) c = 1
        select type (x)
        type is (integer)
            do i = 1, n
                if (x(i) /= k + 100 * i) c = 2
            end do
        class default
            c = 3
        end select
    end function
end module

program class_star_array_result_01
use class_star_array_result_01_m
implicit none
class(*), allocatable :: xs(:), ys(:), zz(:,:)
type(holder) :: h

xs = anys(3, 2)
if (check_int(xs, 2, 3) /= 0) error stop 1
if (lbound(xs, 1) /= 1) error stop 2

xs = anyt(3)
select type (xs)
type is (t)
    if (size(xs) /= 3) error stop 3
    if (any(xs%a /= 5)) error stop 4
class default
    error stop 5
end select

xs = anys(5, 4)
if (check_int(xs, 4, 5) /= 0) error stop 6

zz = any2(2)
select type (zz)
type is (real(8))
    if (any(shape(zz) /= [2, 3])) error stop 7
    if (any(zz /= 2.5d0)) error stop 8
class default
    error stop 9
end select

xs = anyc(2)
select type (xs)
type is (character(len=*))
    if (len(xs) /= 3) error stop 10
    if (any(xs /= 'abc')) error stop 11
class default
    error stop 12
end select

call sub_out(ys)
if (check_int(ys, 3, 4) /= 0) error stop 13

h%v = anys(7, 2)
if (check_int(h%v, 2, 7) /= 0) error stop 14

call move_alloc(h%v, xs)
if (allocated(h%v)) error stop 15
if (check_int(xs, 2, 7) /= 0) error stop 16

call move_alloc(ys, xs)
if (allocated(ys)) error stop 17
if (check_int(xs, 3, 4) /= 0) error stop 18

print *, "ok"
end program
