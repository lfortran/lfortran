program read_direct_record_end_01
! A field that is wider than the rest of a record of a direct access file does
! not continue in the next record: it is padded with blanks, or with PAD='NO'
! it is an end of record
implicit none
character(6), parameter :: records(3) = ["10  20", " 3.5  ", "uvwxyz"]
character(9) :: s
character(4) :: t
character(6) :: v
integer :: u, i, j, k, n, ios
real :: x, y

open(newunit=u, status="scratch", access="direct", form="formatted", recl=6)
do k = 1, 3
    write(u, "(a)", rec=k) records(k)
end do

do k = 1, 3
    s = "#########"
    read(u, "(a9)", rec=k) s
    if (s /= records(k)) error stop 1
    ! The item is longer than the record, and A has no width
    s = "#########"
    read(u, "(a)", rec=k) s
    if (s /= records(k)) error stop 2
    read(u, "(a2,a7)", rec=k) t, s
    if (t /= records(k)(1:2) .or. s /= records(k)(3:6)) error stop 3
    ! Back into the record after such a field
    read(u, "(a9,tl2,a2,t2,a4)", rec=k) s, t, v
    if (s /= records(k) .or. t /= records(k)(5:6)) error stop 4
    if (v /= records(k)(2:5)) error stop 5
end do

read(u, "(i3,i12)", rec=1) i, j
if (i /= 10 .or. j /= 20) error stop 6
read(u, "(f2.0,4x,tl3,f8.0)", rec=1) x, y
if (x /= 10 .or. y /= 20) error stop 7
read(u, "(f10.0)", rec=2) x
if (x /= 3.5) error stop 8
read(u, "(2x,e9.1)", rec=2) x
if (x /= 0.5) error stop 9
! A slash selects the next record
read(u, "(i12/f12.0/a12)", rec=1) i, x, s
if (i /= 1020 .or. x /= 3.5 .or. s /= records(3)) error stop 10

! A WRITE changes only its own record
write(u, "(a3)", rec=2) "new"
do k = 1, 3
    read(u, "(a6)", rec=k) v
    if (k == 2) then
        if (v /= "new") error stop 11
    else
        if (v /= records(k)) error stop 12
    end if
end do
write(u, "(a)", rec=2) records(2)

do k = 1, 3
    read(u, "(a9)", rec=k, pad="no", iostat=ios) s
    if (.not. is_iostat_eor(ios)) error stop 13
    read(u, "(a4,a3)", rec=k, pad="no", iostat=ios) t, s
    if (.not. is_iostat_eor(ios)) error stop 14
end do
read(u, "(f10.0)", rec=2, pad="no", iostat=ios) x
if (.not. is_iostat_eor(ios)) error stop 15
close(u)

! Unformatted records
inquire(iolength=n) i, j
open(newunit=u, status="scratch", access="direct", form="unformatted", recl=n)
do k = 1, 3
    write(u, rec=k) k, 10*k
end do
do k = 3, 1, -1
    read(u, rec=k) i, j
    if (i /= k .or. j /= 10*k) error stop 16
end do
close(u)
print *, "ok"
end program
