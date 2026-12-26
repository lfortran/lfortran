program file_open_19
! RECL= together with an explicit ACCESS='SEQUENTIAL' in OPEN (#18584)
implicit none
integer :: u, ios, i
character(len=10) :: line
character(len=*), parameter :: name = "file_open_19.tmp"

open(newunit=u, file=name, status="replace", form="formatted", &
    access="sequential", recl=80, iostat=ios)
if (ios /= 0) error stop 1
write(u, "(a)") "first"
write(u, "(a)") "second"
rewind(u)
read(u, "(a)") line
if (line /= "first") error stop 2
read(u, "(a)") line
if (line /= "second") error stop 3
read(u, "(a)", iostat=ios) line
if (ios >= 0) error stop 4
close(u, status="delete")

! any case, and trailing blanks
open(newunit=u, status="scratch", form="unformatted", access="Sequential  ", recl=80)
write(u) 1, 2
write(u) 3
rewind(u)
read(u) i
if (i /= 1) error stop 5
read(u) i
if (i /= 3) error stop 6
close(u)

open(newunit=u, status="scratch", form="unformatted", access="DIRECT ", recl=8)
write(u, rec=2) 5, 6
read(u, rec=2) i, ios
if (i /= 5 .or. ios /= 6) error stop 7
close(u)
print *, "ok"
end program
