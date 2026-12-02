program pdt_27
! Components accessed through the parent component of an extension of a
! parameterized derived type, such as `e%t1%a`, where `e` is of a
! specialization whose parent is a specialization of `t1`, and through a
! chain of parent components, such as `g%t2%t1%a`.
implicit none
type :: t1(k)
    integer, kind :: k = 4
    integer(k) :: a
end type
type, extends(t1) :: t2(k2)
    integer, kind :: k2 = 4
    real(k2) :: b
end type
type, extends(t2) :: t3(k3)
    integer, kind :: k3 = 4
    integer(k3) :: c
end type
type(t2(8, 8)) :: e
type(t2) :: f
type(t3(8, 4, 2)) :: g

e%a = 3
e%b = 4
e%t1%a = e%t1%a + 10
if (e%a /= 13_8) error stop 1
if (e%t1%a /= 13_8) error stop 2
if (kind(e%t1%a) /= 8) error stop 3
if (kind(e%b) /= 8) error stop 4

f%t1%a = 7
f%b = 2
if (f%a /= 7) error stop 5
if (kind(f%t1%a) /= 4) error stop 6

g%a = 1
g%b = 2
g%c = 3
g%t1%a = g%t1%a + 20
g%t2%b = g%t2%b + 0.5
if (g%a /= 21_8) error stop 7
if (g%t1%a /= 21_8) error stop 8
if (kind(g%t1%a) /= 8) error stop 9
if (g%t2%b /= 2.5) error stop 10
if (kind(g%t2%b) /= 4) error stop 11
if (kind(g%c) /= 2) error stop 12
g%t2%t1%a = 5
if (g%a /= 5_8) error stop 13
if (g%t2%t1%a /= 5_8) error stop 14
if (kind(g%t2%t1%a) /= 8) error stop 15
print *, e%t1%a, f%t1%a, g%t1%a, g%t2%b
end program
