program write_after_read_01
! A WRITE to a sequential file makes its record the last one of the file, also
! directly after a READ (F2018 12.3.4.3).
implicit none
character(*), parameter :: fname = "write_after_read_01.tmp"
integer :: u, n, ios, val
character(10) :: line
namelist /group/ n

! formatted, after a READ
call start("formatted")
read(u, '(a)') line
if (line /= "first") error stop 1
write(u, '(a)') "new"
call check(2, "new", 10)

! several records in one statement, then more statements
call start("formatted")
read(u, '(a)') line
read(u, '(a)') line
write(u, '(a/a)') "p", "q"
write(u, '(a)') "r"
call check(5, "r", 20)

! list-directed
call start("formatted")
read(u, *) line
write(u, *) 17
call last(2)
read(u, *) n
if (n /= 17) error stop 30
close(u)

! no output list
call start("formatted")
read(u, '(a)') line
write(u, '()')
call check(2, "", 40)
call start("formatted")
read(u, '(a)') line
write(u, *)
call check(2, "", 50)

! the rest of a record after a non-advancing READ is replaced
call start("formatted")
read(u, '(a2)', advance="no") line
write(u, '(a)') "XY"
call check(1, "fiXY", 60)

! a non-advancing WRITE
call start("formatted")
read(u, '(a)') line
write(u, '(a)', advance="no") "ab"
write(u, '(a)') "cd"
call check(2, "abcd", 70)

! namelist, after a READ and after REWIND
n = 5
call start("formatted")
read(u, '(a)') line
write(u, nml=group)
call check_group(2, 80)
call start("formatted")
write(u, nml=group)
call check_group(1, 90)

! BACKSPACE after a READ replaces the record that was read
call start("formatted")
read(u, '(a)') line
read(u, '(a)') line
backspace(u)
write(u, '(a)') "new"
call check(2, "new", 100)

! ENDFILE after a READ
call start("formatted")
read(u, '(a)') line
endfile(u)
call check(1, "first", 110)

! after the end of the file
call start("formatted")
do
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) exit
end do
backspace(u)
write(u, '(a)') "new"
call check(5, "new", 120)

! a file that is closed and opened again
call start("formatted")
close(u)
open(newunit=u, file=fname, status="old")
read(u, '(a)') line
write(u, '(a)') "new"
call check(2, "new", 130)
call start("formatted")
close(u)
open(newunit=u, file=fname, status="old", position="append")
write(u, '(a)') "new"
call check(5, "new", 140)

! READ, WRITE, REWIND, READ, WRITE on one connection
call start("formatted")
read(u, '(a)') line
write(u, '(a)') "a", "b", "c"
rewind(u)
read(u, '(a)') line
read(u, '(a)') line
if (line /= "a") error stop 150
write(u, '(a)') "z"
call check(3, "z", 151)

! unformatted
call start("unformatted")
read(u) val
write(u) 20
rewind(u)
read(u) val
read(u) val
if (val /= 20) error stop 160
read(u, iostat=ios) val
if (ios >= 0) error stop 161
close(u, status="delete")
print *, "ok"

contains

subroutine start(form)
character(*), intent(in) :: form
integer :: i
open(newunit=u, file=fname, form=form, status="replace")
if (form == "unformatted") then
    do i = 1, 4
        write(u) i
    end do
else
    write(u, '(a)') "first", "second", "third", "fourth"
end if
rewind(u)
end subroutine

subroutine last(nrec)
! Check that the file has nrec records, and position it before the last one.
integer, intent(in) :: nrec
integer :: i, stat
rewind(u)
i = 0
do
    read(u, '(a)', iostat=stat) line
    if (stat /= 0) exit
    i = i + 1
end do
if (i /= nrec) then
    print *, "records:", i, "expected:", nrec
    error stop 2
end if
rewind(u)
do i = 1, nrec - 1
    read(u, '(a)') line
end do
end subroutine

subroutine check(nrec, text, code)
integer, intent(in) :: nrec, code
character(*), intent(in) :: text
call last(nrec)
read(u, '(a)') line
if (line /= text) then
    print *, code, line
    error stop 3
end if
close(u, status="delete")
end subroutine

subroutine check_group(first, code)
! The group starts at record `first` and ends the file.
integer, intent(in) :: first, code
integer :: i, stat
rewind(u)
do i = 1, first - 1
    read(u, '(a)') line
end do
n = 0
read(u, nml=group, iostat=stat)
if (stat /= 0 .or. n /= 5) error stop 4
read(u, '(a)', iostat=stat) line
if (stat >= 0) then
    print *, code, line
    error stop 5
end if
close(u, status="delete")
end subroutine
end program
