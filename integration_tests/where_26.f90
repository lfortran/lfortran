module where_26_mod
implicit none
real :: hm(2)
contains
    real function total()
        total = sum(hm)
    end function

    elemental real function ratio(x)
        real, intent(in) :: x
        ratio = x / hm(2)
    end function
end module

program where_26
use where_26_mod
implicit none
integer :: a(3), c(3), d(3), dst(4), i
real :: f(4), g(4), h(4), e(3), r(3), s(2)
real, target :: t(8)
real, pointer :: p1(:), p2(:)
logical :: m(4), k(4), m3(3), m7(7)

! A vector subscript that is an array assigned before (#15596)
a = [1, 2, 3]
c = 0
d = [10, 20, 30]
m3 = .true.
where (m3)
    a = 4 - a
    c = d(a) + 1
end where
print *, a, c
if (any(a /= [3, 2, 1])) error stop
if (any(c /= [31, 21, 11])) error stop

! An element of an array assigned before (#15597)
a = [1, 2, 3]
c = 0
where (m3)
    a = 4 - a
    c = a(3) + d
end where
print *, c
if (any(c /= [11, 21, 31])) error stop

! WHERE and ELSEWHERE assign overlapping sections (#17252)
dst = 0
m3 = [.true., .false., .true.]
where (m3)
    dst(1:3) = 1
elsewhere
    dst(2:4) = 2
end where
print *, dst
if (any(dst /= [1, 0, 2, 0])) error stop

! A nested construct, with a masked ELSEWHERE, reading elements assigned
! at other indices
m = [.true., .true., .false., .true.]
k = [.true., .false., .true., .true.]
f = 1
g = 0
h = 0
where (m)
    h = 2
    where (k)
        f = 5
        g = f(4:1:-1) + h(4:1:-1)
    elsewhere (f(4:1:-1) > 3)
        g = -1
    elsewhere
        f = 9
        g = f(4:1:-1) * 10
    end where
    h = g(4:1:-1)
end where
print *, f
print *, g
print *, h
if (any(f /= [5.0, 9.0, 1.0, 5.0])) error stop
if (any(g /= [7.0, 10.0, 0.0, 7.0])) error stop
if (any(h /= [7.0, 0.0, 0.0, 7.0])) error stop

! An element read before a later statement assigns it at another index
m = .true.
f = [1, 2, 3, 4]
g = 0
where (m)
    g = f(4:1:-1)
    f = 7
end where
print *, g
if (any(g /= [4.0, 3.0, 2.0, 1.0])) error stop
if (any(f /= 7.0)) error stop

m = [.false., .false., .true., .true.]
f = [1, 2, 3, 4]
g = 0
where (m)
    g = f(4:1:-1)
elsewhere
    f = 0
end where
print *, g
if (any(g /= [0.0, 0.0, 2.0, 1.0])) error stop
if (any(f /= [0.0, 0.0, 3.0, 4.0])) error stop

! Elements assigned by two statements at different indices
m = .true.
dst = 0
where (m)
    dst(4:1:-1) = [1, 2, 3, 4]
    dst = 9
end where
print *, dst
if (any(dst /= 9)) error stop

! An array constructor of elements assigned before and after it
e = [1, 2, 3]
r = 0
m3 = .true.
where (m3)
    e = 7
    r = [e(3), e(2), e(1)]
    e = 1
end where
print *, r
if (any(r /= 7.0)) error stop
if (any(e /= 1.0)) error stop

! Through an associate name
m = .true.
f = [1, 2, 3, 4]
g = 0
associate (q => f)
    where (m)
        f = 7
        g = q(4:1:-1) + 1
    end where
end associate
print *, g
if (any(g /= 8.0)) error stop

f = [1, 2, 3, 4]
g = 0
associate (q => f(4:1:-1))
    where (m)
        q = 7
        g = f
    end where
end associate
print *, g
if (any(g /= 7.0)) error stop

! Through pointers
t(1:4) = [1, 2, 3, 4]
g = 0
p1 => t(4:1:-1)
where (m)
    t(1:4) = 7
    g = p1
end where
print *, g
if (any(g /= 7.0)) error stop

t = [(real(i), i = 1, 8)]
p1 => t(1:7)
p2 => t(2:8)
m7 = [.true., .true., .false., .true., .true., .true., .true.]
where (m7)
    p2 = 0
    p2 = p1
end where
print *, t
if (any(t /= [1.0, 1.0, 0.0, 4.0, 4.0, 0.0, 0.0, 0.0])) error stop

! Functions reading an array assigned before
hm = 1
s = 0
where (m(1:2))
    hm = 3
    s = hm / total()
end where
print *, s
if (any(s /= 0.5)) error stop

hm = 1
s = 0
where (m(1:2))
    hm = 3
    s = ratio(hm)
end where
print *, s
if (any(s /= 1.0)) error stop
end program
