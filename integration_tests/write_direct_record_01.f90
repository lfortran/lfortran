! An unformatted direct access WRITE defines the whole record REC=, and only it
program write_direct_record_01
implicit none
character(8) :: name, text
character(2) :: r
character(8) :: names(2)
character(:), allocatable :: long
integer :: a(4), b(4), i, ios, length

! A single character item is written to the record REC=
name = "rectilin"
open(10, status="scratch", access="direct", recl=16, form="unformatted")
write(10, rec=1) 5, "abcd"
write(10, rec=2) name
write(10, rec=5) name(1:4)
write(10, rec=4) "xy" // name(1:2)
read(10, rec=1) i, text(1:4)
if (i /= 5 .or. text(1:4) /= "abcd") error stop 1
read(10, rec=2) text
if (text /= "rectilin") error stop 2
read(10, rec=5) text(1:4)
if (text(1:4) /= "rect") error stop 3
read(10, rec=4) text(1:4)
if (text(1:4) /= "xyre") error stop 4
names = ["first   ", "second  "]
write(10, rec=3) names
read(10, rec=3) text, name
if (text /= "first" .or. name /= "second") error stop 5
allocate(character(3) :: long)
long = "def"
write(10, rec=2, iostat=ios) long
if (ios /= 0) error stop 6
read(10, rec=2) text(1:3)
if (text(1:3) /= "def") error stop 7
close(10)

! The first WRITE is not to the first record
open(10, status="scratch", access="direct", recl=2, form="unformatted")
write(10, rec=3) "ab"
read(10, rec=3, iostat=ios) r
if (ios /= 0 .or. r /= "ab") error stop 8
close(10)

! A short record is complete, also at the end of the file
open(10, file="write_direct_record_01.dat", access="direct", recl=16, &
    form="unformatted", status="replace")
a = [1, 2, 3, 4]
write(10, rec=1) a
write(10, rec=2) a
write(10, rec=3) a(1:2)
write(10, rec=1) a(1)
read(10, rec=3, iostat=ios) b
if (ios /= 0) error stop 9
if (any(b(1:2) /= [1, 2])) error stop 10
read(10, rec=2) b
if (any(b /= a)) error stop 11

! A WRITE that does not fit into the record is an error, and does not change
! the next one
write(10, rec=1, iostat=ios) a, 5
if (ios <= 0) error stop 12
close(10)
open(10, file="write_direct_record_01.dat", access="direct", recl=16, &
    form="unformatted", status="old")
read(10, rec=2) b
if (any(b /= a)) error stop 13
write(10, rec=1, iostat=ios) (a, i = 1, 2)
if (ios <= 0) error stop 14
close(10)

! There is no record 0 or -1: nothing is written (#18033)
do i = -1, 0
    open(10, file="write_direct_record_01.dat", access="direct", recl=16, &
        form="unformatted", status="old")
    read(10, rec=1) b
    write(10, rec=i, iostat=ios) 7
    if (ios <= 0) error stop 17
    close(10)
end do
open(10, file="write_direct_record_01.dat", access="direct", recl=16, &
    form="unformatted", status="old")
read(10, rec=2) b
if (any(b /= a)) error stop 18
close(10)
inquire(file="write_direct_record_01.dat", size=length)
if (length /= 48) error stop 15
open(10, file="write_direct_record_01.dat")
close(10, status="delete")

! A record longer than the buffer of zeros
open(10, status="scratch", access="direct", recl=10000, form="unformatted")
write(10, rec=2) 7
write(10, rec=1) 6
read(10, rec=2) i, (b, ios = 1, 600)
if (i /= 7) error stop 16
close(10)

print *, "ok"
end program
