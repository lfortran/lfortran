program equivalence_58
! The value of an array assignment is evaluated before the target is defined,
! also if it reads the storage of the target through another object of an
! EQUIVALENCE set
implicit none
call check_integer()
call check_real()

contains

subroutine check_integer()
! `expected` holds 1 + n*(x(4:1:-1) + 1)
integer :: x(4), n, expected(4)
integer :: f1(4), f2(4), g1(4), g2(4), g3(4)
integer :: h(5), h1(4), h2(4), t(4), first
integer :: p1(4)
real(4) :: p2(4)
equivalence (f1, f2)
equivalence (g1, g2, g3)
equivalence (h(1), h1(1)), (h(2), h2(1))
equivalence (t, first)
equivalence (p1, p2)
x = [4, -7, 9, 2]
n = 3
expected = [10, 31, -17, 16]

f1 = x
f1 = 1 + n*(f2(4:1:-1) + 1)
if (any(f1 /= expected)) error stop 1
f1 = x
f2 = 1 + n*(f1(4:1:-1) + 1)
if (any(f1 /= expected)) error stop 2
f1 = x
f1(1:4) = 1 + n*(f2(4:1:-1) + 1)
if (any(f1 /= expected)) error stop 3
f1 = x
f1(2:4) = 1 + n*(f2(1:3) + 1)
if (any(f1 /= [4, 16, -17, 31])) error stop 4
f1 = x
f1 = n*(f1 + f2(1))
if (any(f1 /= [24, -9, 39, 18])) error stop 5
! The same elements
f1 = x
f1 = 1 + n*(f2 + f1)
if (any(f1 /= [25, -41, 55, 13])) error stop 6
g1 = x
g1 = 1 + n*(g3(4:1:-1) + 1)
if (any(g2 /= expected)) error stop 7
h1 = x
h2 = 1 + n*(h1 + 1)
if (any(h2 /= [16, -17, 31, 10])) error stop 8
if (h1(1) /= 4) error stop 9
t = x
t = n*(t + first)
if (any(t /= [24, -9, 39, 18])) error stop 10
! Views of a different type
p1 = x
p2 = 1 + n*(p1(4:1:-1) + 1)
if (any(p2 /= expected)) error stop 11
end subroutine

subroutine check_real()
! `expected` holds 1 + n*(x(4:1:-1) + 1)
real(8) :: x(4), n, expected(4)
real(8) :: f1(4), f2(4), g1(4), g2(4), g3(4)
real(8) :: h(5), h1(4), h2(4), t(4), first
real(8) :: p1(4)
integer(8) :: p2(4)
equivalence (f1, f2)
equivalence (g1, g2, g3)
equivalence (h(1), h1(1)), (h(2), h2(1))
equivalence (t, first)
equivalence (p1, p2)
x = [4, -7, 9, 2]
n = 3
expected = [10, 31, -17, 16]

f1 = x
f1 = 1 + n*(f2(4:1:-1) + 1)
if (any(f1 /= expected)) error stop 12
f1 = x
f2 = 1 + n*(f1(4:1:-1) + 1)
if (any(f1 /= expected)) error stop 13
f1 = x
f1(1:4) = 1 + n*(f2(4:1:-1) + 1)
if (any(f1 /= expected)) error stop 14
f1 = x
f1(2:4) = 1 + n*(f2(1:3) + 1)
if (any(f1 /= [4, 16, -17, 31])) error stop 15
f1 = x
f1 = n*(f1 + f2(1))
if (any(f1 /= [24, -9, 39, 18])) error stop 16
! The same elements
f1 = x
f1 = 1 + n*(f2 + f1)
if (any(f1 /= [25, -41, 55, 13])) error stop 17
g1 = x
g1 = 1 + n*(g3(4:1:-1) + 1)
if (any(g2 /= expected)) error stop 18
h1 = x
h2 = 1 + n*(h1 + 1)
if (any(h2 /= [16, -17, 31, 10])) error stop 19
if (h1(1) /= 4) error stop 20
t = x
t = n*(t + first)
if (any(t /= [24, -9, 39, 18])) error stop 21
! Views of a different type
p1 = x
p2 = 1 + n*(p1(4:1:-1) + 1)
if (any(p2 /= expected)) error stop 22
end subroutine

end program
