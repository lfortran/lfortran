program read_implied_do_count_01
! The iteration count of an implied DO loop of a READ, with steps and
! variables near the largest integer: end - start + step does not fit in the
! type of the variable
implicit none
integer, parameter :: i8 = selected_int_kind(18)
integer :: a(12), i, n, m, u
integer(i8) :: k, m8
integer(1) :: j1, m1
character(80) :: c = "11 12 13 14 15 16 17"
integer, allocatable :: h(:), w(:)

a = 0
read(c, *) (a(i), i=1,10,2147483640), n
if (a(1) /= 11 .or. any(a(2:) /= 0) .or. n /= 12) error stop 1

a = 0; n = 0
m = 2147483640
read(c, *) (a(i), i=2,12,m), n
if (a(2) /= 11 .or. count(a /= 0) /= 1 .or. n /= 12) error stop 2
if (i /= 2147483642) error stop 3

! Downwards, and loops without iterations
a = 0; n = 0
m = -2147483640
read(c, *) (a(i), i=12,1,m), n
if (a(12) /= 11 .or. count(a /= 0) /= 1 .or. n /= 12) error stop 4
a = 0; n = 0
read(c, *) (a(i), i=1,12,m), (a(i), i=12,1,-m), n
if (any(a /= 0) .or. n /= 11 .or. i /= 12) error stop 5

! integer(8)
a = 0; n = 0
m8 = huge(m8) - 100
read(c, *) (a(k), k=2,12,m8), n
if (a(2) /= 11 .or. count(a /= 0) /= 1 .or. n /= 12) error stop 6
a = 0; n = 0
read(c, *) (a(k), k=12,2,-m8), (a(k), k=2,12,-m8), n
if (a(12) /= 11 .or. count(a /= 0) /= 1 .or. n /= 12) error stop 7

! integer(1) from -100 to 100
allocate(w(-100:100))
w = 0; m1 = 2
open(newunit=u, status="scratch", form="unformatted")
write(u) [(i, i=1,102)]
rewind(u)
read(u) (w(j1), j1=-100_1,100_1,m1), n
if (any(w(-100:100:2) /= [(i, i=1,101)]) .or. n /= 102) error stop 8
if (any(w(-99:99:2) /= 0) .or. j1 /= 102) error stop 9
rewind(u)
! An array with bounds near the largest integer
allocate(h(huge(1)-3:huge(1)-1))
h = 0
read(u) (h(i), i=huge(1)-3,huge(1)-1), n
if (any(h /= [1, 2, 3]) .or. n /= 4 .or. i /= huge(1)) error stop 10
close(u)
end program
