module where_30_mod
implicit none
integer :: gm(4)
contains
    elemental integer function eg(x)
        integer, intent(in) :: x
        eg = mod(x + gm(3), 19)
    end function
end module

! Components of TARGET and POINTER structures, and components reached
! through a pointer component, read in a WHERE construct after an earlier
! statement of the construct assigned them
program where_30
use where_30_mod
implicit none
type :: tt
    integer :: v(4), u(4)
end type
type :: hh
    type(tt), pointer :: p
end type
type(tt), target :: ts, x
type(tt), pointer :: ps
type(hh) :: h
integer, target :: t(4)
integer, pointer :: pt(:)
integer :: a(4), r(4), y(4), i
logical :: m(4)

m = [.true., .false., .true., .true.]
gm = 1

! A component target reading itself after an earlier statement assigned it
a = 5
ts%u = [(i, i = 1, 4)]
where (m)
    ts%u = a
    ts%u = ts%u * 2 + 1
end where
if (any(ts%u /= [11, 2, 11, 11])) error stop 1

! Another component of the same TARGET structure
ts%v = [(i, i = 1, 4)]
ts%u = 0
where (m)
    ts%v = 7
    ts%u = ts%v + 2
end where
if (any(ts%v /= [7, 2, 7, 7])) error stop 2
if (any(ts%u /= [9, 0, 9, 9])) error stop 3

! An unaliased target reading a component of a TARGET structure
ts%v = [(i, i = 1, 4)]
r = 0
where (m)
    ts%v = 7
    r = ts%v + 2
end where
if (any(r /= [9, 0, 9, 9])) error stop 4

! A component of a POINTER structure
allocate(ps)
ps%v = [(i, i = 1, 4)]
r = 0
where (m)
    ps%v = 7
    r = ps%v + 2
end where
if (any(ps%v /= [7, 2, 7, 7])) error stop 5
if (any(r /= [9, 0, 9, 9])) error stop 6
deallocate(ps)

! A component reached through a pointer component
h%p => x
x%v = [(i, i = 1, 4)]
r = 0
where (m)
    h%p%v = 7
    r = h%p%v + 2
end where
if (any(x%v /= [7, 2, 7, 7])) error stop 7
if (any(r /= [9, 0, 9, 9])) error stop 8

! A nested mask reading a component of a TARGET structure
ts%v = [(i, i = 1, 4)]
r = 0
where (m)
    ts%v = 7
    where (ts%v > 5) r = 1
end where
if (any(r /= [1, 0, 1, 1])) error stop 9

! Elemental references with operands that read a component of a TARGET
! structure
ts%v = [(i, i = 1, 4)]
r = 0
where (m)
    ts%v = eg(abs(ts%v) - ts%v)
    r = eg(abs(ts%v + 2))
end where
if (any(ts%v /= [1, 2, 1, 1])) error stop 10
if (any(r /= [4, 0, 4, 4])) error stop 11

! A TARGET target whose value reads it through a pointer at other elements
! after an earlier statement
t = [(i, i = 1, 4)]
pt => t
y = 0
where (m)
    y = 3
    t = pt(4:1:-1) + y
end where
if (any(t /= [7, 2, 5, 4])) error stop 12

print *, "ok"
end program
