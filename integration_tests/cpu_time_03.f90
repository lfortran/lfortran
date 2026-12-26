program cpu_time_03
! CPU_TIME and MVBITS with pointer and allocatable actual arguments:
! the dummy arguments are neither pointers nor allocatable.
implicit none
type :: timer
    real, pointer :: p => null()
    real(8), allocatable :: a
end type
real, target :: t
real, pointer :: p4, q4
real(8), pointer :: p8
real, allocatable :: a4
real(8), allocatable :: a8
type(timer) :: w
integer, pointer :: from, frompos, length, to, topos
integer, allocatable :: afrom, ato
integer(8), pointer :: to8
integer(8), allocatable :: ato8
integer :: x

t = -1
p4 => t
call cpu_time(p4)
if (t < 0) error stop 1
if (.not. associated(p4, t)) error stop 2

allocate(q4, p8, a4, a8, w%p, w%a)
q4 = -1
p8 = -1
a4 = -1
a8 = -1
w%p = -1
w%a = -1
call cpu_time(q4)
call cpu_time(p8)
call cpu_time(a4)
call cpu_time(a8)
call cpu_time(w%p)
call cpu_time(w%a)
if (q4 < t) error stop 3
if (p8 < 0) error stop 4
if (a4 < q4) error stop 5
if (a8 < p8) error stop 6
if (w%p < a4) error stop 7
if (w%a < a8) error stop 8

! A plain variable next to them
t = -1
call cpu_time(t)
if (t < w%p) error stop 9

allocate(from, frompos, length, to, topos, afrom, ato, to8, ato8)
from = 7
frompos = 0
length = 2
to = 0
topos = 1
call mvbits(from, frompos, length, to, topos)
if (to /= 6) error stop 10
afrom = 7
ato = 8
call mvbits(afrom, 0, 2, ato, 0)
if (ato /= 11) error stop 11
to8 = 0
call mvbits(7_8, 0, 3, to8, 40)
if (to8 /= 7 * 2_8**40) error stop 12
ato8 = 0
call mvbits(to8, 40, 2, ato8, 33)
if (ato8 /= 3 * 2_8**33) error stop 13
! TO may be the same variable as FROM
call mvbits(to, 1, 2, to, 4)
if (to /= 54) error stop 14
! Pointer and plain variables mixed
x = 0
call mvbits(from, frompos, 1, x, topos)
if (x /= 2) error stop 15
to = 0
x = 5
call mvbits(x, 0, 3, to, 3)
if (to /= 40) error stop 16

deallocate(q4, p8, w%p, from, frompos, length, to, topos, to8)
print *, "ok"
end program
