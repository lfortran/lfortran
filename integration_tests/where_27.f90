module where_27_mod
implicit none
contains
    elemental real function rf(x)
        real, intent(in) :: x
        rf = 2 * x
    end function

    elemental integer function ri(x)
        integer, intent(in) :: x
        ri = 2 * x
    end function
end module

program where_27
use where_27_mod
implicit none
type :: box
    integer :: x(4)
end type
type :: state
    integer :: a(4), b(4), c(4)
end type
type :: outer
    type(state) :: in
end type
type :: fields
    real, allocatable :: rho(:), e(:), p(:)
end type
integer :: p(4), q(4), w(4), y(4), idx(4), i
integer, target :: t(4)
real :: f(4), g(4)
type(box) :: b
type(state) :: s
type(outer) :: o
type(fields) :: st
logical :: m(4)

m = .true.

! Operations nested in other operations read an array assigned before
p = 1; q = 1; w = 1; y = 0
where (m)
    p = 7
    y = (p - w) - q
end where
print *, y
if (any(y /= 5)) error stop

q = 1; y = 0
where (m)
    q = 7
    y = -(q - 1) * 2
end where
print *, y
if (any(y /= -12)) error stop

! An operation in the argument of an elemental intrinsic function
q = 1; p = 0
where (m)
    q = 7
    p = max(q - 1, 0)
end where
print *, p
if (any(p /= 6)) error stop

! An operation in the argument of an elemental function
f = 1; g = 0
where (m)
    f = 7
    g = rf(f + 1)
end where
print *, g
if (any(g /= 16)) error stop

! An operation in the mask of a nested construct
q = 1; p = 0
where (m)
    q = 6
    where (mod(q + 1, 2) == 1) p = 1
end where
print *, p
if (any(p /= 1)) error stop

q = 1; y = 0
where (m)
    q = [1, 2, 3, 4]
    where (.not. (mod(q + 1, 2) == 0))
        y = q * 10 - 1
    elsewhere (q - 1 > 1)
        y = -(q + 1)
    end where
end where
print *, y
if (any(y /= [0, 19, -4, 39])) error stop

! An operation on an array constructor, whose elements are evaluated in
! the construct
q = [1, 2, 3, 4]; y = 0; m = [.true., .false., .true., .true.]
where (m) y = abs(3 + [q(4), q(3), q(2), q(1)])
print *, y
if (any(y /= [7, 0, 5, 4])) error stop

y = 0
where (m) y = mod(1 + [(q(5 - i), i = 1, 4)], 50)
print *, y
if (any(y /= [5, 0, 3, 2])) error stop
m = .true.

! A target that may be aliased, a component and a vector subscript
w = 1; t = 0
where (m)
    w = 7
    t = ri(w + 1)
end where
print *, t
if (any(t /= 16)) error stop

w = 1; t = 0
where (m)
    w = 7
    t = abs(w + 1)
end where
print *, t
if (any(t /= 8)) error stop

q = 1; w = 1; b%x = 0
where (m)
    q = 7
    b%x = (q - w) - w
end where
print *, b%x
if (any(b%x /= 5)) error stop

q = 1; y = 0; idx = [4, 3, 2, 1]
where (m)
    q = 7
    y(idx) = q + 1
end where
print *, y
if (any(y /= 8)) error stop

! The value reads its own target, an array assigned before and a component
q = 1; y = 1; b%x = 2
where (m)
    q = 7
    y = y + q + b%x
end where
print *, y
if (any(y /= 10)) error stop

! A section target whose value reads its whole variable and an array
! assigned before (#14901)
p = [1, 2, 3, 4]; q = 0; w = [10, 20, 30, 40]
where (p > 0)
    q = 5
    p(1:4) = p + q + w(4:1:-1)
end where
print *, p
if (any(p /= [46, 37, 28, 19])) error stop

! A TARGET target that reads an array assigned before and itself
y = 0; t = 1
where (m)
    y = 3
    t = y * 2 + t
end where
print *, t
if (any(t /= 7)) error stop

! Components of a scalar structure that read each other at the same element
s%a = 1; s%b = [1, 2, 3, 4]; s%c = 0
where (m)
    s%a = s%a * 3 + 4
    s%b = s%a * 2 + s%b
    s%c = max(s%a - 1, 0) * s%b
end where
print *, s%a, s%b, s%c
if (any(s%a /= 7)) error stop
if (any(s%b /= [15, 16, 17, 18])) error stop
if (any(s%c /= [90, 96, 102, 108])) error stop

s%a = [1, 2, 3, 4]; s%b = 0
where (s%a > 1)
    s%a = 7
    s%b = max(s%a - 1, 0)
end where
print *, s%a, s%b
if (any(s%a /= [1, 7, 7, 7])) error stop
if (any(s%b /= [0, 6, 6, 6])) error stop

o%in%a = [1, 2, 3, 4]; o%in%b = 1
where (m)
    o%in%a = o%in%a + 1
    o%in%b = (o%in%a - o%in%b) * 2
end where
print *, o%in%b
if (any(o%in%b /= [2, 4, 6, 8])) error stop

allocate(st%rho(4), st%e(4), st%p(4))
st%rho = [1, 2, 3, 4]; st%e = 2; st%p = 0
where (st%rho > 1.5)
    st%rho = st%rho * 2 + 1
    st%e = st%rho * 0.5 + st%e
    st%p = 0.25 * st%rho * st%e
end where
print *, st%p
if (any(abs(st%rho - [1.0, 5.0, 7.0, 9.0]) > 1e-6)) error stop
if (any(abs(st%e - [2.0, 4.5, 5.5, 6.5]) > 1e-6)) error stop
if (any(abs(st%p - [0.0, 5.625, 9.625, 14.625]) > 1e-6)) error stop

! Components of a scalar structure that read each other at other elements
s%a = [1, 2, 3, 4]; s%b = 0
where (m)
    s%a = s%a * 10
    s%b = s%a(4:1:-1) + s%b
end where
print *, s%b
if (any(s%b /= [40, 30, 20, 10])) error stop

s%a = [1, 2, 3, 4]; s%c = 0
where (m)
    s%c = s%a(4:1:-1) + 1
    s%a = 0
end where
print *, s%c
if (any(s%c /= [5, 4, 3, 2])) error stop
if (any(s%a /= 0)) error stop
end program
