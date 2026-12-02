! A DIMENSION statement gives an array shape to one of several pointers and
! allocatables declared with the same scalar type; the others stay scalars.
program pointer_25
implicit none
real, pointer :: q
real, pointer :: p
dimension :: p(:)
real, allocatable :: a
real, allocatable :: b
dimension b(:)
real, target :: x, y(3)

x = 1.5
y = [1.0, 2.0, 3.0]
q => x
p => y
allocate(a, b(4))
a = 2.5
b = 7.0
if (q /= 1.5) error stop
if (size(p) /= 3) error stop
if (p(3) /= 3.0) error stop
if (a /= 2.5) error stop
if (size(b) /= 4) error stop
if (sum(b) /= 28.0) error stop
print *, q, p, a, b
end program
