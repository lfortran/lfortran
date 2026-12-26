module select_type_82_mod
! Inside a type guard block the selector of SELECT TYPE is a variable, so an
! associate name for it, or for a part of it, shares its storage and can be
! defined when the selector can be defined.
implicit none
type :: base
    integer :: i = 0
end type
type, extends(base) :: ws
    real :: a(3) = 0
    real, allocatable :: b(:)
    character(4) :: s = "abcd"
end type
type :: holder
    class(base), allocatable :: w
end type
contains

subroutine fill(a, v)
    real, intent(out) :: a(:)
    real, intent(in) :: v
    a = v
end subroutine

subroutine add_one(i)
    integer, intent(inout) :: i
    i = i + 1
end subroutine

subroutine part_of_dummy(w)
    class(base), intent(inout) :: w
    select type (w)
    class is (ws)
        associate (a => w%a, b => w%b, i => w%i, e => w%a(2), s => w%s(2:3))
            call fill(a, 5.0)
            call fill(b, 6.0)
            call add_one(i)
            e = 7
            s = "xy"
        end associate
    end select
    select type (w)
    type is (ws)
        associate (a => w%a(::2))
            call fill(a, 8.0)
        end associate
    end select
end subroutine

subroutine part_of_component(h)
    class(holder), intent(inout) :: h
    associate (w => h%w)
        select type (w)
        class is (ws)
            associate (a => w%a)
                call fill(a, 9.0)
            end associate
        end select
    end associate
end subroutine

subroutine whole(w)
    class(base), intent(inout) :: w
    select type (w)
    type is (ws)
        associate (q => w)
            q%i = 10
            q%a(1) = 11
            call fill(q%b, 12.0)
        end associate
    end select
    select type (w)
    class is (ws)
        associate (q => w)
            q%i = q%i + 1
            associate (a => q%a)
                a(2) = 13
            end associate
        end associate
    end select
end subroutine

subroutine whole_intrinsic(w)
    class(*), intent(inout) :: w
    select type (w)
    type is (integer)
        associate (q => w)
            q = 14
            call add_one(q)
        end associate
    type is (real)
        associate (q => w)
            q = 2.5
        end associate
    type is (character(*))
        associate (q => w)
            q(2:3) = "zz"
        end associate
    end select
end subroutine

integer function read_only(w) result(r)
    class(base), intent(in) :: w
    r = -1
    select type (w)
    type is (ws)
        associate (q => w, a => w%a)
            r = q%i + nint(sum(a))
        end associate
    end select
end function

end module

program select_type_82
use select_type_82_mod
implicit none
type(ws) :: x
type(holder) :: h
integer :: i
real :: r
character(4) :: c

allocate(x%b(2))
call part_of_dummy(x)
if (any(x%a /= [8.0, 7.0, 8.0])) error stop 1
if (any(x%b /= 6.0)) error stop 2
if (x%i /= 1) error stop 3
if (x%s /= "axyd") error stop 4

allocate(ws :: h%w)
call part_of_component(h)
select type (w => h%w)
type is (ws)
    if (any(w%a /= 9.0)) error stop 5
class default
    error stop 6
end select

call whole(x)
if (x%i /= 11) error stop 7
if (any(x%a /= [11.0, 13.0, 8.0])) error stop 8
if (any(x%b /= 12.0)) error stop 9
if (read_only(x) /= 43) error stop 10

i = 1
r = 1
c = "abcd"
call whole_intrinsic(i)
call whole_intrinsic(r)
call whole_intrinsic(c)
if (i /= 15) error stop 11
if (r /= 2.5) error stop 12
if (c /= "azzd") error stop 13
end program
