program write_after_read_02
! A WRITE to a stream file directly after a READ writes at the current position
! (#21504). An unformatted file keeps the data that follows. A formatted file
! ends after the record of an advancing WRITE (#19042).
implicit none
character(*), parameter :: fname = "write_after_read_02.tmp"
integer :: u, i, k
integer(1) :: b1, b(2)
character(3) :: c
real(8) :: r
integer :: a(5)
complex :: z

! unformatted, without POS=
call start_numbers()
read(u) i
write(u) 20
read(u) i
if (i /= 3) error stop 1
write(u) 40
read(u) i
if (i /= 5) error stop 2
call check_numbers([1, 20, 3, 40, 5], 10)

! unformatted, with POS= on the READ, on the WRITE and on both
call start_numbers()
read(u, pos=5) i
if (i /= 2) error stop 3
write(u) 30
call check_numbers([1, 2, 30, 4, 5], 20)
call start_numbers()
read(u) i
write(u, pos=13) 40
write(u) 50
call check_numbers([1, 2, 3, 40, 50], 30)
call start_numbers()
read(u, pos=17) i
write(u, pos=1) 10
read(u, pos=9) i
if (i /= 3) error stop 4
write(u, pos=9) 30
call check_numbers([10, 2, 30, 4, 5], 40)

! an update of every item of the file
call start_numbers()
do k = 1, 5
    read(u, pos=4*k-3) i
    write(u, pos=4*k-3) 2*i
end do
call check_numbers([2, 4, 6, 8, 10], 50)

! the types that are read in their own way
call start_numbers()
read(u) b1
write(u) 7_1
call check_bytes(2, 7, 60)
call start_numbers()
read(u) b
write(u) 7_1
call check_bytes(3, 7, 61)
call start_numbers()
read(u) c
write(u) char(7)
call check_bytes(4, 7, 62)
call start_numbers()
read(u) r
write(u) 7_1
call check_bytes(9, 7, 63)
call start_numbers()
read(u) z
write(u) 7_1
call check_bytes(9, 7, 64)

! formatted
call start_lines()
read(u, '(a)') c
write(u, '(a)') "new"
call check_text("one|new|", 70)
call start_lines()
read(u, *) c
write(u, '(a)') "x", "y"
call check_text("one|x|y|", 80)
call start_lines()
write(u, '(a)') "z"
call check_text("z|", 90)
call start_lines()
read(u, '(a)') c
write(u, '(a)', pos=9) "xyz"
call check_text("one|two|xyz|", 100)

! a non-advancing WRITE keeps what follows until the record is complete
call start_lines()
read(u, '(a)') c
write(u, '(a)', advance="no") "a"
write(u, '(a)', advance="no") "b"
write(u, '(a)') "c"
call check_text("one|abc|", 110)
print *, "ok"

contains

subroutine start_numbers()
open(newunit=u, file=fname, access="stream", form="unformatted", status="replace")
write(u) [1, 2, 3, 4, 5]
rewind(u)
end subroutine

subroutine start_lines()
open(newunit=u, file=fname, access="stream", form="formatted", status="replace")
write(u, '(a)') "one", "two", "six"
rewind(u)
end subroutine

subroutine check_numbers(expected, code)
integer, intent(in) :: expected(5), code
integer :: n
close(u)
open(newunit=u, file=fname, access="stream", form="unformatted", status="old")
inquire(unit=u, size=n)
read(u) a
if (n /= 20 .or. any(a /= expected)) then
    print *, code, n, a
    error stop 5
end if
close(u, status="delete")
end subroutine

subroutine check_bytes(pos, expected, code)
integer, intent(in) :: pos, expected, code
integer(1) :: byte
integer :: n
close(u)
open(newunit=u, file=fname, access="stream", form="unformatted", status="old")
inquire(unit=u, size=n)
read(u, pos=pos) byte
if (n /= 20 .or. byte /= expected) then
    print *, code, n, byte
    error stop 6
end if
close(u, status="delete")
end subroutine

subroutine check_text(expected, code)
! `|` in the expected text is the end of a record
character(*), intent(in) :: expected
integer, intent(in) :: code
character(20) :: line, text
integer :: stat
close(u)
open(newunit=u, file=fname, access="stream", form="formatted", status="old")
text = ""
do
    read(u, '(a)', iostat=stat) line
    if (stat /= 0) exit
    text = trim(text) // trim(line) // "|"
end do
if (text /= expected) then
    print *, code, text
    error stop 7
end if
close(u, status="delete")
end subroutine
end program
