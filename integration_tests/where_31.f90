module where_31_mod
implicit none
real :: mx(4)
type :: box
    integer :: v
end type
type :: pair
    integer :: a, b
end type
type :: inner
    integer :: a(4)
end type
type :: outer
    type(inner) :: in
end type
type :: holder
    type(pair) :: items(4)
end type
contains
    pure subroutine copy_val(v, r)
        real, intent(in) :: v
        real, intent(out) :: r
        r = v * 10.0
    end subroutine

    pure real function id_fn(v)
        real, intent(in) :: v
        id_fn = v * 10.0
    end function

    elemental real function f_sub_arg(x)
        real, intent(in) :: x
        real :: r
        call copy_val(mx(1), r)
        f_sub_arg = x + r
    end function

    elemental real function f_fn_arg(x)
        real, intent(in) :: x
        f_fn_arg = x + id_fn(mx(1))
    end function

    integer function total_mx()
        total_mx = nint(sum(mx))
    end function

    subroutine alias_enclosing(o1, o2, m, arr)
        type(outer), target, intent(inout) :: o1
        type(outer), target, intent(in) :: o2
        logical, intent(in) :: m(4)
        type(inner), intent(out) :: arr(4)
        arr = inner([0, 0, 0, 0])
        where (m)
            o1%in%a = 7
            arr = o2%in
        end where
    end subroutine
end module

! Target reads passed as procedure actual arguments, inside structure
! constructors, and through whole derived-type targets or enclosing components
program where_31
use where_31_mod
implicit none
real :: y(4)
integer :: a(4), r(4)
type(box) :: b(4)
type(pair) :: p(4)
type(outer), target :: o
type(inner) :: arr(4)
type(holder) :: h
logical :: m(4)

m = [.true., .false., .true., .true.]

! Elemental functions passing target storage as an actual argument
mx = [1, 2, 3, 4]
mx = f_sub_arg(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 1

mx = [1, 2, 3, 4]
mx = f_fn_arg(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 2

mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = f_sub_arg(mx) + y
end where
if (any(mx /= [12, 2, 14, 15])) error stop 3

mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = f_fn_arg(mx) + y
end where
if (any(mx /= [12, 2, 14, 15])) error stop 4

! Structure constructor operands inside WHERE reading target storage or calling
! a function that reads it
a = [1, 2, 3, 4]
b = box(0)
where (m)
    a = 7
    b = box(a(4))
end where
if (any(b%v /= [7, 0, 7, 7])) error stop 5

mx = 1
b = box(0)
where (m)
    mx = 3
    b = box(total_mx())
end where
if (any(b%v /= [10, 0, 10, 10])) error stop 6

! Component read of a whole derived-type array target
p = pair(1, 2)
r = 0
where (m)
    p = pair(7, 8)
    r = p%a + 1
end where
if (any(r /= [8, 0, 8, 8])) error stop 7

! Component read of a whole derived-type component array target
h%items = pair(1, 2)
r = 0
where (m)
    h%items = pair(7, 8)
    r = h%items%a + 1
end where
if (any(r /= [8, 0, 8, 8])) error stop 8

! Enclosing component read of a nested component target
o%in%a = [1, 2, 3, 4]
arr = inner([0, 0, 0, 0])
where (m)
    o%in%a = 7
    arr = o%in
end where
if (any(arr(1)%a /= [7, 2, 7, 7])) error stop 9
if (any(arr(3)%a /= [7, 2, 7, 7])) error stop 10
if (any(arr(4)%a /= [7, 2, 7, 7])) error stop 11

! Same through aliasing TARGET dummy arguments
o%in%a = [1, 2, 3, 4]
call alias_enclosing(o, o, m, arr)
if (any(arr(1)%a /= [7, 2, 7, 7])) error stop 12
if (any(arr(3)%a /= [7, 2, 7, 7])) error stop 13
if (any(arr(4)%a /= [7, 2, 7, 7])) error stop 14

print *, "ok"
end program
