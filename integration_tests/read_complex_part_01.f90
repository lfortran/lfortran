! READ into the real or imaginary part of a complex variable (#19484)
program read_complex_part_01
implicit none
type :: holder_t
    complex :: c
    complex :: arr(2)
end type
complex :: z, za(3), w(4), zm(3, 3)
complex(8) :: z8
complex, allocatable :: zal(:)
complex, target :: tz(4)
complex, pointer :: pz(:)
type(holder_t) :: t
character(32) :: s
integer :: i, j, n, u

z = (0.0, 0.0)
s = "1.5"
read(s, *) z%re
s = "-2.5"
read(s, *) z%im
if (z /= (1.5, -2.5)) error stop 1

s = "   3.250"
read(s, '(f8.3)') z%re
if (z /= (3.25, -2.5)) error stop 2

z8 = (0.0d0, 0.0d0)
s = "1.25 -4.75"
read(s, *) z8%re, z8%im
if (z8 /= (1.25d0, -4.75d0)) error stop 3

za = (0.0, 0.0)
s = "1.0 2.0 3.0"
read(s, *) za%re
s = "-7.5"
read(s, *) za(2)%im
if (any(za /= [(1.0, 0.0), (2.0, -7.5), (3.0, 0.0)])) error stop 4

w = (0.0, 0.0)
s = "5.0 6.0"
read(s, *) w(1:3:2)%im
if (any(w /= [(0.0, 5.0), (0.0, 0.0), (0.0, 6.0), (0.0, 0.0)])) error stop 5

za = (0.0, 0.0)
s = "4.0 5.0 6.0"
read(s, *) (za(i)%im, i = 1, 3)
if (any(za /= [(0.0, 4.0), (0.0, 5.0), (0.0, 6.0)])) error stop 6

n = 3
za = (0.0, 0.0)
s = "1.0 2.0 3.0"
read(s, *) (za(i)%re, i = 1, n)
if (any(za /= [(1.0, 0.0), (2.0, 0.0), (3.0, 0.0)])) error stop 11
if (i /= 4) error stop 12

za = (0.0, 0.0)
s = "1 2 3 4 5 6"
read(s, *) (za(i)%re, za(i)%im, i = 1, 3)
if (any(za /= [(1.0, 2.0), (3.0, 4.0), (5.0, 6.0)])) error stop 13

w = (0.0, 0.0)
s = " 1.0 2.0"
read(s, '(2f4.1)') w(2:4:2)%re
if (any(w /= [(0.0, 0.0), (1.0, 0.0), (0.0, 0.0), (2.0, 0.0)])) error stop 14

tz = (0.0, 0.0)
pz => tz(4:1:-2)
s = "1.0 2.0"
read(s, *) pz%re
if (any(tz /= [(0.0, 0.0), (2.0, 0.0), (0.0, 0.0), (1.0, 0.0)])) error stop 15

t%c = (0.0, 0.0)
t%arr = (0.0, 0.0)
s = "1.5 -2.5 8.0 9.0"
read(s, *) t%c%re, t%c%im, t%arr%re
if (t%c /= (1.5, -2.5)) error stop 7
if (any(t%arr /= [(8.0, 0.0), (9.0, 0.0)])) error stop 8

allocate(zal(2))
zal = (1.0, 1.0)
s = "7.0 8.0"
read(s, *) zal%im
if (any(zal /= [(1.0, 7.0), (1.0, 8.0)])) error stop 9

open(newunit=u, status="scratch")
write(u, *) "2.5 3.5"
rewind(u)
z = (0.0, 0.0)
read(u, *) z%im, z%re
close(u)
if (z /= (3.5, 2.5)) error stop 10

! Nested loops, formatted and list-directed, with a run-time inner bound
n = 2
s = " 1 2 3 4 5 6"
zm = (0.0, 0.0)
read(s, '(6f2.0)') ((zm(i, j)%re, j = 1, n), i = 1, 3)
if (any(zm%re /= reshape([1., 3., 5., 2., 4., 6., 0., 0., 0.], [3, 3]))) error stop 16
if (any(zm%im /= 0.0)) error stop 17
if (i /= 4 .or. j /= 3) error stop 18
zm = (0.0, 0.0)
read(s, *) ((zm(i, j)%im, j = 1, n), i = 1, 3)
if (any(zm%im /= reshape([1., 3., 5., 2., 4., 6., 0., 0., 0.], [3, 3]))) error stop 19
if (any(zm%re /= 0.0)) error stop 20

print *, "PASS"
end program
