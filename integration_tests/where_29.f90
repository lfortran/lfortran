module where_29_mod
implicit none
type :: inner
    real :: a(4)
end type
real :: mx(4)
contains
    ! Elemental functions that read a module variable through a BLOCK, an
    ! ASSOCIATE or a pure subroutine
    elemental real function fblk(x)
        real, intent(in) :: x
        block
            fblk = x + mx(1) * 10
        end block
    end function

    elemental real function fas(x)
        real, intent(in) :: x
        associate (z => mx(1))
            fas = x + z * 10
        end associate
    end function

    pure subroutine read_mx(x, r)
        real, intent(in) :: x
        real, intent(out) :: r
        r = x + mx(1) * 10
    end subroutine

    elemental real function fsub(x)
        real, intent(in) :: x
        call read_mx(x, fsub)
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

! The value of an assignment is evaluated before any element of its target
! is defined (Fortran 2018 10.2.1.2 and 10.2.3.2). GFortran 15 does not look
! into the bodies of elemental functions, and gets most of these cases wrong,
! so this test is run with LFortran only.
program where_29
use where_29_mod
implicit none
type :: outer
    type(inner) :: in
end type
type(outer) :: q
real :: y(4)
logical :: m(4)

m = [.true., .false., .true., .true.]

mx = [1, 2, 3, 4]
mx = fblk(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 1

mx = [1, 2, 3, 4]
mx = fas(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 2

mx = [1, 2, 3, 4]
where (m)
    mx = fsub(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 3

mx = [1, 2, 3, 4]
where (m)
    mx = fblk(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 4

mx = [1, 2, 3, 4]
where (m)
    mx = fas(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 5

mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = fblk(mx) + y
end where
if (any(mx /= [12, 2, 14, 15])) error stop 6

mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = fas(mx) + y
end where
if (any(mx /= [12, 2, 14, 15])) error stop 7

q%in%a = [1, 2, 3, 4]
where (m)
    q%in%a = finner(q%in%a, q%in)
end where
if (any(q%in%a /= [11, 2, 13, 14])) error stop 8

print *, "ok"
end program
