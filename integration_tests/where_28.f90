module where_28_mod
implicit none
type :: inner
    real :: a(4)
end type
real :: mx(4)
real, target :: mt(4)
real, pointer :: mp(:)
contains
    ! Elemental functions that read a module variable, or a pointer to one,
    ! through a pure subroutine
    pure subroutine read_mx(x, r)
        real, intent(in) :: x
        real, intent(out) :: r
        r = x + mx(1) * 10
    end subroutine

    elemental real function fsub(x)
        real, intent(in) :: x
        call read_mx(x, fsub)
    end function

    pure subroutine read_mp(x, r)
        real, intent(in) :: x
        real, intent(out) :: r
        r = x + mp(1) * 10
    end subroutine

    elemental real function fptr(x)
        real, intent(in) :: x
        call read_mp(x, fptr)
    end function

    pure subroutine read_inner(st, r)
        type(inner), intent(in) :: st
        real, intent(out) :: r
        r = st%a(1) * 10
    end subroutine

    elemental real function finner(x, st)
        real, intent(in) :: x
        type(inner), intent(in) :: st
        real :: r
        call read_inner(st, r)
        finner = x + r
    end function
end module

program where_28
use where_28_mod
implicit none
type :: outer
    type(inner) :: in
end type
type(outer) :: q
real :: y(4)
logical :: m(4)

m = [.true., .false., .true., .true.]

! The value of an assignment is evaluated before any element of its target
! is defined, also when an elemental function reads the target through a
! subroutine.
mx = [1, 2, 3, 4]
mx = fsub(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 1

mt = [1, 2, 3, 4]
mp => mt
mt = fptr(mt)
if (any(mt /= [11, 12, 13, 14])) error stop 2

q%in%a = [1, 2, 3, 4]
q%in%a = finner(q%in%a, q%in)
if (any(q%in%a /= [11, 12, 13, 14])) error stop 3

! The same in WHERE constructs
mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = fsub(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 4
if (any(y /= [1, 0, 1, 1])) error stop 5

mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = fsub(mx) + y
end where
if (any(mx /= [12, 2, 14, 15])) error stop 6

mt = [1, 2, 3, 4]
mp => mt
y = 0
where (m)
    y = 1
    mt = fptr(mt) + y
end where
if (any(mt /= [12, 2, 14, 15])) error stop 7

print *, "ok"
end program
