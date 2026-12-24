program read_direct_no_record_01
! A READ of a record that a direct access file does not have is an error, not
! an end-of-file condition (#18643)
use, intrinsic :: iso_fortran_env, only: iostat_end, iostat_eor
implicit none
integer :: u, ios, k, a(2)
character(len=8) :: s
character(len=64) :: msg
logical :: took_err

! formatted
open(newunit=u, status="scratch", access="direct", form="formatted", recl=8)
write(u, "(a)", rec=1) "one"
write(u, "(a)", rec=3) "three"
msg = "unchanged"
read(u, "(a)", rec=1, iostat=ios, iomsg=msg) s
if (ios /= 0 .or. s /= "one" .or. msg /= "unchanged") error stop 1
read(u, "(a)", rec=2, iostat=ios) s
if (ios /= 0) error stop 2
read(u, "(a)", rec=3, iostat=ios) s
if (ios /= 0 .or. s /= "three") error stop 3
s = "kept"
read(u, "(a)", rec=4, iostat=ios, iomsg=msg) s
if (ios <= 0) error stop 4
if (is_iostat_end(ios) .or. is_iostat_eor(ios)) error stop 5
if (msg == "unchanged") error stop 6
took_err = .false.
read(u, "(a)", rec=9, err=10) s
error stop 7
10 took_err = .true.
if (.not. took_err) error stop 8
! the unit is still usable, and the record can be written
write(u, "(a)", rec=4, iostat=ios) "four"
if (ios /= 0) error stop 9
read(u, "(a)", rec=4, iostat=ios) s
if (ios /= 0 .or. s /= "four") error stop 10
read(u, "(a)", rec=1) s
if (s /= "one") error stop 11
close(u)

! unformatted
open(newunit=u, status="scratch", access="direct", recl=8)
read(u, rec=1, iostat=ios) k
if (ios <= 0) error stop 12
write(u, rec=1) 11, 12
write(u, rec=2) 21, 22
read(u, rec=2, iostat=ios) a
if (ios /= 0 .or. any(a /= [21, 22])) error stop 13
read(u, rec=3, iostat=ios) a
if (ios <= 0 .or. ios == iostat_end .or. ios == iostat_eor) error stop 14
do k = 1, 5
    read(u, rec=k, iostat=ios) a
    if (ios /= 0) exit
    if (any(a /= [10*k + 1, 10*k + 2])) error stop 15
end do
if (k /= 3) error stop 16
close(u)

! at the end of a sequential file it is still an end-of-file condition
open(newunit=u, status="scratch")
write(u, *) 1
rewind(u)
read(u, *) k
read(u, *, iostat=ios) k
if (ios /= iostat_end) error stop 17
close(u)
print *, "ok"
end program
