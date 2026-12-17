module where_25_mod
implicit none

type :: comp
    real, allocatable :: x(:)
end type

contains

    subroutine assumed_shape(w, f)
        real, intent(in) :: w(:)
        real, intent(inout) :: f(:)
        where (w > 0.0)
            f(:) = 7
            f(:) = f(:) + 1
        elsewhere
            f(1:4) = 2
            f(1:4) = f(1:4) * 3
        end where
    end subroutine

    subroutine column_section(lo, hi, iw, w, ptot, f)
        integer, intent(in) :: lo, hi, iw
        real, intent(in) :: w(4), ptot(4)
        real, intent(inout) :: f(4, 2)
        where (w(lo:hi) < 0.0)
            f(lo:hi, iw) = 0.0
        elsewhere
            f(lo:hi, iw) = ptot(lo:hi) * 2.0
            f(lo:hi, iw) = f(lo:hi, iw) - 1.0
            f(lo:hi, iw) = f(lo:hi, iw) * 3.0
        end where
    end subroutine

end module

program where_25
use where_25_mod
implicit none
real :: w(4), ptot(4), f(4, 2), g(4), h(2), d(3), e(3)
integer :: ix(3), a1, b1
logical :: m(3)
type(comp) :: s

w = [1.0, -1.0, 2.0, 3.0]
ptot = [1.0, 2.0, 3.0, 4.0]

h = 0
where (h == 0)
    h(:) = 7
    h(:) = h(:) + 1
end where
print *, h
if (any(h /= 8.0)) error stop

g = 0.5
call assumed_shape(w, g)
print *, g
if (any(g /= [8.0, 6.0, 8.0, 8.0])) error stop

f = 0.5
call column_section(1, 4, 2, w, ptot, f)
print *, f(:, 2)
if (any(f(:, 2) /= [3.0, 0.0, 15.0, 21.0])) error stop
if (any(f(:, 1) /= 0.5)) error stop

f = 0.5
call column_section(2, 3, 1, w, ptot, f)
print *, f(:, 1)
if (any(f(:, 1) /= [0.5, 0.0, 15.0, 0.5])) error stop
if (any(f(:, 2) /= 0.5)) error stop

g = 0.5
where (w(1:4) > 0.0)
    g(1:4) = 7
    g(1:4) = g(1:4) + 1
elsewhere
    g(1:4) = -1
    g(1:4) = g(1:4) * 4
end where
print *, g
if (any(g /= [8.0, -4.0, 8.0, 8.0])) error stop

! The second statement reads elements that the first one assigns at
! other indices
f(:, 1) = 1
g = 0
where (ptot(1:3) > 0.0)
    f(1:3, 1) = 7
    g(1:3) = f(2:4, 1)
end where
print *, g
if (any(g /= [7.0, 7.0, 1.0, 0.0])) error stop

h = 1
g = 0
where (w(1:2) > 0.0)
    h = 3
    g(1:2) = h / sum(h)
end where
print *, g
if (any(g /= [0.75, 0.0, 0.0, 0.0])) error stop

! An array constructor of variables, filled by scalar statements
a1 = 1
b1 = 2
m = [.true., .false., .true.]
ix = 0
where (m) ix = [a1, b1, a1]
print *, ix
if (any(ix /= [1, 0, 1])) error stop

! An array constructor of elements assigned by the statement before it
e = 1
d = 0
where (m)
    e = 7
    d = [e(3), e(2), e(1)] + 1
end where
print *, d
if (any(d /= [8.0, 0.0, 8.0])) error stop

! A component read at the element being assigned, then at other elements
allocate(s%x(3))
s%x = [1.0, 2.0, 3.0]
d = 0
where (s%x > 1.5)
    s%x = -s%x
    d = s%x
end where
print *, d
if (any(s%x /= [1.0, -2.0, -3.0])) error stop
if (any(d /= [0.0, -2.0, -3.0])) error stop
where (m)
    s%x = 5
    d = s%x(3:1:-1)
end where
print *, d
if (any(s%x /= [5.0, -2.0, 5.0])) error stop
if (any(d /= [5.0, -2.0, 5.0])) error stop
end program
