module write_err_label_01_m
    implicit none

    type :: cell
        integer :: n = 0
    contains
        procedure :: put
        generic :: write(unformatted) => put
    end type

contains

    subroutine put(dtv, unit, iostat, iomsg)
        class(cell), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        if (dtv%n < 0) then
            iostat = 77
            iomsg = "negative cell"
        else
            write(unit, iostat=iostat, iomsg=iomsg) dtv%n
        end if
    end subroutine

    ! The smallest record length in which two integers fit
    integer function shortest_record(lu) result(length)
        integer, intent(in) :: lu
        integer :: trial, back(2)
        length = 0
        do trial = 1, 40
            open(lu, status="scratch", access="direct", form="unformatted", recl=trial)
            write(lu, rec=2, err=5) 11, 22
            read(lu, rec=2) back
            if (back(1) == 11 .and. back(2) == 22) length = trial
5           close(lu)
            if (length > 0) return
        end do
    end function

end module

! The ERR= specifier of a WRITE statement
program write_err_label_01
    use write_err_label_01_m
    implicit none
    character(*), parameter :: name = "write_err_label_01.txt"
    integer :: lu, taken, i, ios
    integer(8) :: long_ios
    character(3) :: adv
    character(6) :: text
    type(cell) :: good, bad
    namelist /group/ taken

    taken = 0
    bad%n = -1
    good%n = 4

    ! No error: the branch is not taken
    open(newunit=lu, file=name, status="replace", action="write")
    write(lu, *, err=900) 1, 2
    write(lu, "(a)", err=900) "third"
    write(lu, *, err=900) "blank"
    write(lu, "(i3)", advance="no", err=900) 5
    write(lu, 100, err=900) 6
    write(text, "(i6)", err=900) 123456
    if (text /= "123456") error stop 1
    close(lu)

    ! The file cannot be written: every form of the statement takes the branch
    open(newunit=lu, file=name, status="old", action="read")
    write(lu, *, err=10) 1, 2
    error stop 2
10  taken = taken + 1
    write(lu, "(a)", err=20) "text"
    error stop 3
20  taken = taken + 1
    write(lu, *, err=30) "text"
    error stop 4
30  taken = taken + 1
    write(lu, 100, err=40) 7
    error stop 5
40  taken = taken + 1
    adv = "no"
    write(lu, "(i3)", advance=adv, err=50) 7
    error stop 6
50  taken = taken + 1
    write(unit=lu, fmt="(3i3)", err=60) (i, i = 1, 3)
    error stop 7
60  taken = taken + 1

    ! ERR= together with IOSTAT= of the default and of another kind
    ios = 0
    write(lu, "(i3)", iostat=ios, err=70) 7
    error stop 8
70  if (ios <= 0) error stop 9
    long_ios = 0
    write(lu, 100, err=80, iostat=long_ios) 7
    error stop 10
80  if (long_ios <= 0) error stop 11
    write(lu, nml=group, err=90)
    error stop 12
90  taken = taken + 1
    close(lu, status="delete")
    if (taken /= 7) error stop 13

    ! A record of a direct access file is too short
    i = shortest_record(33)
    inquire(iolength=ios) 11, 22
    if (i /= ios) error stop 14

    ! The label is shared, and the branch leaves a loop
    open(newunit=lu, status="scratch", access="direct", form="unformatted", recl=ios)
    do i = 1, 5
        if (i < 4) then
            write(lu, rec=i, err=200) i
        else
            write(lu, rec=i, err=200) i, i, i
        end if
    end do
    error stop 15
200 if (i /= 4) error stop 16
    close(lu)

    ! A defined output procedure returns an error
    open(newunit=lu, status="scratch", form="unformatted")
    write(lu, err=900) good
    write(lu, err=900) good, 5
    write(lu, err=210) bad
    error stop 17
210 write(lu, err=220) good, bad, 5
    error stop 18
220 close(lu)
    print *, "ok"
    stop

100 format(i4)
900 error stop 19
end program
