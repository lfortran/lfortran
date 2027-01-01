program inquire_recl_01
! RECL= of a unit connected for sequential access is the maximum record
! length, not -1, the value for a unit that is not connected (#18583)
implicit none
integer :: u, r
integer(8) :: r8
character(len=*), parameter :: name = "inquire_recl_01.tmp"

r = 77
inquire(unit=47, recl=r)
if (r /= -1) error stop 1

open(newunit=u, status="scratch")
inquire(unit=u, recl=r)
if (r < 132) error stop 2
write(u, "(a)") "text"
rewind(u)
inquire(unit=u, recl=r8)
if (r8 < 132) error stop 3
close(u)
inquire(unit=u, recl=r)
if (r /= -1) error stop 4

open(newunit=u, status="scratch", form="unformatted")
inquire(unit=u, recl=r)
if (r < 132) error stop 5
close(u)

! the maximum given to OPEN
open(newunit=u, file=name, status="replace", recl=200)
inquire(unit=u, recl=r)
if (r /= 200) error stop 6
inquire(file=name, recl=r)
if (r /= 200) error stop 7
write(u, "(a)") "first"
write(u, "(a)") "second"
rewind(u)
read(u, "()")
close(u)
open(newunit=u, file=name, status="old", access="sequential")
inquire(file=name, recl=r)
if (r < 132) error stop 8
close(u, status="delete")

open(newunit=u, status="scratch", access="direct", recl=12)
inquire(unit=u, recl=r)
if (r /= 12) error stop 9
close(u)

open(newunit=u, status="scratch", access="stream")
inquire(unit=u, recl=r)
if (r /= -2) error stop 10
close(u)

inquire(unit=6, recl=r)
if (r < 132) error stop 11
print *, "ok"
end program
