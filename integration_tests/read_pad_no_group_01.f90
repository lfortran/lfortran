! PAD='NO' also holds for the edit descriptors in a group of a format: a field
! past the end of the record is an end-of-record condition (#21503).
program read_pad_no_group_01
    use iso_fortran_env, only: iostat_eor
    implicit none
    character(len=12) :: formats(5) = [character(len=12) :: &
        "(4i3)", "(4(i3))", "(2(2i3))", "(i3,(3i3))", "(2(i3,(i3)))"]
    character(len=2) :: s(3)
    integer :: v(4), u, k, stat

    open(newunit=u, status="scratch", pad="no")
    write(u, "(a)") " 10 20 30 4"
    write(u, "(a)") " 50 60 70 80"
    do k = 1, size(formats)
        rewind(u)
        v = -1
        read(u, formats(k), iostat=stat) v
        if (stat /= iostat_eor) error stop 1
        if (any(v(1:3) /= [10, 20, 30])) error stop 2
        ! A record that is long enough is read as before
        rewind(u)
        read(u, "()")
        read(u, formats(k), iostat=stat) v
        if (stat /= 0) error stop 3
        if (any(v /= [50, 60, 70, 80])) error stop 4
    end do

    ! PAD= in the READ statement overrides the one of the unit
    rewind(u)
    read(u, "(2(2i3))", pad="yes", iostat=stat) v
    if (stat /= 0) error stop 5
    if (any(v /= [10, 20, 30, 4])) error stop 6
    rewind(u)
    s = "??"
    read(u, "(a2,2(6x,a2))", pad="yes", iostat=stat) s
    if (stat /= 0) error stop 7
    if (s(1) /= " 1" .or. s(2) /= "0 " .or. s(3) /= "") error stop 8
    close(u)
    print *, "ok"
end program read_pad_no_group_01
