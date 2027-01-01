! Substrings of array elements as items of an implied do loop of a READ
program read_implied_do_substring_01
implicit none
type :: item
    character(8) :: name
end type
character(24) :: w(3), v(3)
character(8) :: a(2, 2)
character(16) :: t
character(4) :: one
type(item) :: s(3)
integer :: n, k, m, u, ios

w = [character(24) :: "head__data__one_____abcd", "drawdown__two_______efgh", &
    "subsidence__three___ijkl"]
k = 3

! Unformatted stream, bounds known only at run time
open(newunit=u, form="unformatted", access="stream", status="scratch")
write(u) "days            ", (w(n)(1:20), n = 1, k)
rewind(u)
v = repeat("z", 24)
read(u) t, (v(n)(1:20), n = 1, k)
if (t /= "days") error stop 1
do n = 1, k
    if (v(n) /= w(n)(1:20) // "zzzz") error stop 2
end do
! Past the end of the file
read(u, iostat=ios) (v(n)(1:20), n = 1, k)
if (ios >= 0) error stop 3
close(u)

! Unformatted sequential: single characters, bounds that use the loop
! variable, a negative step, nested loops, components, other items
open(newunit=u, form="unformatted", status="scratch")
write(u) 7, "abc", "xyzuvw", 8
write(u) "11", "21", "12", "22"
write(u) "P1", "P2", "P3"
rewind(u)
one = "...."
v = repeat("-", 24)
read(u) m, (one(n:n), n = 1, 3), (v(n)(n:n+1), n = k, 1, -1), k
if (m /= 7 .or. k /= 8) error stop 4
if (one /= "abc.") error stop 5
if (v(3)(1:6) /= "--xy--") error stop 6
if (v(2)(1:6) /= "-zu---") error stop 7
if (v(1)(1:6) /= "vw----") error stop 8
a = "********"
k = 2
read(u) ((a(m, n)(3:4), m = 1, k), n = 1, k)
if (a(1, 1) /= "**11****") error stop 9
if (a(2, 1) /= "**21****") error stop 10
if (a(1, 2) /= "**12****") error stop 11
if (a(2, 2) /= "**22****") error stop 12
do n = 1, 3
    s(n)%name = "????????"
end do
k = 3
read(u) (s(n)%name(2:3), n = 1, k)
if (s(1)%name /= "?P1?????") error stop 13
if (s(2)%name /= "?P2?????") error stop 14
if (s(3)%name /= "?P3?????") error stop 15
close(u)

! List-directed, from a file and from a character variable
open(newunit=u, status="scratch")
write(u, "(a)") "red green blue"
rewind(u)
v = repeat("z", 24)
read(u, *) (v(n)(2:6), n = 1, k)
if (v(1)(1:7) /= "zred  z") error stop 16
if (v(2)(1:7) /= "zgreenz") error stop 17
if (v(3)(1:7) /= "zblue z") error stop 18
close(u)
t = "p qq rrr"
v = repeat("z", 24)
read(t, *) (v(n)(1:3), n = 1, k)
if (v(1)(1:4) /= "p  z") error stop 19
if (v(2)(1:4) /= "qq z") error stop 20
if (v(3)(1:4) /= "rrrz") error stop 21
print *, "ok"
end program
