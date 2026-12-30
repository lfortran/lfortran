program read_nonadvance_eor_07
! An end of record in a non-advancing READ without IOSTAT= and EOR= ends the
! program with an error, also with END= and ERR=
implicit none
integer :: u, n
character(10) :: line
open(newunit=u, status="scratch")
write(u, "(a)") "min max", "second record"
rewind(u)
read(u, "(a4)", advance="no", size=n, end=10, err=10) line
if (n /= 4 .or. line /= "min") stop
read(u, "(a)", advance="no", size=n, end=10, err=10) line
10 print *, "the end of the record did not stop the program", n
end program
