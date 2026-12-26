program read_direct_record_end_02
! A field that starts at or after the end of a record of a direct access file
! is blank, as in a sequential file. GFortran does this only for sequential
! files, hence no gfortran label: here it signals the end of the file, or
! returns other characters of the record.
implicit none
character(6), parameter :: records(3) = ["111111", "222222", "333333"]
character(6) :: s
character(4) :: t
integer :: u, i, j, k, ios

open(newunit=u, status="scratch", access="direct", form="formatted", recl=6)
do k = 1, 3
    write(u, "(a)", rec=k) records(k)
end do
do k = 1, 3
    t = "####"
    read(u, "(a6,a4)", rec=k) s, t
    if (s /= records(k) .or. t /= "") error stop 1
    j = -1
    read(u, "(i8,i3)", rec=k) i, j
    if (i /= 111111*k .or. j /= 0) error stop 2
    t = "####"
    read(u, "(6x,a4)", rec=k) t
    if (t /= "") error stop 3
    t = "####"
    read(u, "(9x,a4)", rec=k) t
    if (t /= "") error stop 4
    t = "####"
    read(u, "(a6,tr2,a4)", rec=k) s, t
    if (s /= records(k) .or. t /= "") error stop 5
    t = "####"
    read(u, "(t8,a4)", rec=k) t
    if (t /= "") error stop 6
    ! Back into the record
    read(u, "(9x,tl5,a4)", rec=k) t
    if (t /= records(k)(1:2)) error stop 7
    read(u, "(6x,a4)", rec=k, pad="no", iostat=ios) t
    if (.not. is_iostat_eor(ios)) error stop 8
    read(u, "(9x,a4)", rec=k, pad="no", iostat=ios) t
    if (.not. is_iostat_eor(ios)) error stop 9
    ! Exactly the whole record; also an end of record with GFortran
    read(u, "(a6)", rec=k, pad="no", iostat=ios) s
    if (ios /= 0 .or. s /= records(k)) error stop 10
end do
close(u)
print *, "ok"
end program
