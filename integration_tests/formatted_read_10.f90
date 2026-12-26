program formatted_read_10
! The control edit descriptors after the last item of a formatted READ are
! processed until a data edit descriptor, a colon or the end of the format.
implicit none
integer :: u, i, ios, none(0)
character(3) :: a, b, c
character(20) :: rec(3), one(1)
character(60) :: msg
character(8) :: lines

open(newunit=u, status="scratch", form="formatted")
do i = 1, 8
    write(u, '(a,i2.2,a)') "r", i, "abcdefg"
end do

! No items: a READ with only a format skips records
rewind(u)
read(u, 10)
10 format(//)
call expect("r04")
read(u, '(/)')
call expect("r07")
rewind(u)
read(u, '()')
call expect("r02")
rewind(u)
read(u, '(/,a3)')
call expect("r03")
rewind(u)
read(u, '(/,i3)') none
call expect("r03")
rewind(u)
read(u, '(3x)', advance="no")
call expect("abc")

! Slash edits after the last item
rewind(u)
read(u, '(a3,/)') a
if (a /= "r01") error stop
call expect("r03")
rewind(u)
read(u, '(a//)') a
if (a /= "r01") error stop
call expect("r04")
rewind(u)
read(u, '(a3,2/)') a
call expect("r04")
rewind(u)
read(u, '(a3,2(/),a3)') a
call expect("r04")
rewind(u)
read(u, '(a3,5x,/)') a
call expect("r03")

! The rest of a repeated group, up to the next data edit descriptor
rewind(u)
read(u, '(3(a3,/))') a, b
if (a /= "r01" .or. b /= "r02") error stop
call expect("r04")
rewind(u)
read(u, '(*(a3,/))') a, b
if (a /= "r01" .or. b /= "r02") error stop
call expect("r04")

! Reversion, and then the control edits after the last item
rewind(u)
read(u, '(a3,/)') a, b, c
if (a /= "r01" .or. b /= "r03" .or. c /= "r05") error stop
call expect("r07")

! A colon ends the format control
rewind(u)
read(u, '(a3,:,/)') a
call expect("r02")

! Positioning in the record matters for a nonadvancing READ
rewind(u)
read(u, '(a3,2x)', advance="no") a
call expect("cde")
rewind(u)
read(u, '(a3,tl2)', advance="no") a
call expect("01a")
rewind(u)
read(u, '(a3,/)', advance="no") a
call expect("r02")

! End of file
rewind(u)
read(u, '(6/)')
read(u, '(a3,/)', iostat=ios) a
if (a /= "r08") error stop
if (.not. is_iostat_end(ios)) error stop
rewind(u)
read(u, '(8/)', iostat=ios)
if (.not. is_iostat_end(ios)) error stop
rewind(u)
read(u, '(7/)', iostat=ios)
if (ios /= 0) error stop
read(u, '(/,i3)', iostat=ios) none
if (.not. is_iostat_end(ios)) error stop
rewind(u)
read(u, '(7/)')
msg = "unset"
read(u, '()', iostat=ios, iomsg=msg)
if (.not. is_iostat_end(ios) .or. msg == "unset") error stop
rewind(u)
read(u, '(6/)')
read(u, '(a3,/)', end=20) a
error stop
20 if (a /= "r08") error stop

! End of record: characters are read from past the end
rewind(u)
read(u, '(a3,20x,a3)', advance="no", iostat=ios) a, b
if (.not. is_iostat_eor(ios) .or. a /= "r01") error stop
call expect("r02")
close(u)

! The last record has no newline: its end is not an end of file for X
open(newunit=u, file="formatted_read_10.txt", status="replace", access="stream", form="unformatted")
write(u) "aaa" // new_line("a") // "bbb"
close(u)
open(newunit=u, file="formatted_read_10.txt", status="old")
read(u, '()')
read(u, '(a3,1x)', advance="no", iostat=ios) a
if (ios /= 0 .or. a /= "bbb") error stop
rewind(u)
read(u, '()')
a = " "
read(u, '(a3,2x)', advance="no", end=30) a
if (a /= "bbb") error stop
rewind(u)
read(u, '(/,a3,/)', iostat=ios) a
if (.not. is_iostat_end(ios) .or. a /= "bbb") error stop
! The same for a slash, which ends that record
rewind(u)
read(u, '()')
read(u, '(a3,/)', advance="no", iostat=ios) a
if (ios /= 0 .or. a /= "bbb") error stop
read(u, '(a3)', iostat=ios) a
if (.not. is_iostat_end(ios)) error stop
rewind(u)
read(u, '()')
a = " "
read(u, '(a2,/)', advance="no", end=30) a
if (a /= "bb") error stop
rewind(u)
read(u, '()')
read(u, '(a3,//)', advance="no", iostat=ios) a
if (.not. is_iostat_end(ios) .or. a /= "bbb") error stop
! TL does not go back to the record that the slash ended
rewind(u)
read(u, '()')
read(u, '(a3,/,tl2)', advance="no", iostat=ios) a
if (ios /= 0 .or. a /= "bbb") error stop
read(u, '(a3)', iostat=ios) a
if (.not. is_iostat_end(ios)) error stop
close(u, status="delete")
goto 40
30 error stop
40 continue

! X transmits no characters, so it is no end of file if no record is left
call no_record("sequential", "")
call no_record("stream", "")
call no_record("sequential", "aaa" // new_line("a"))
call no_record("stream", "aaa" // new_line("a"))

! Direct access: after the last record, a slash selects a record that is not read
open(newunit=u, status="scratch", access="direct", form="formatted", recl=3)
write(u, '(a3)', rec=1) "aaa"
write(u, '(a3)', rec=2) "bbb"
read(u, '(/)', rec=1, iostat=ios)
if (ios /= 0) error stop
read(u, '(/)', rec=2, iostat=ios)
if (ios /= 0) error stop
read(u, '(a3,/)', rec=2, iostat=ios) a
if (ios /= 0 .or. a /= "bbb") error stop
read(u, '(a3,/,a3)', rec=1, iostat=ios) a, b
if (ios /= 0 .or. a /= "aaa" .or. b /= "bbb") error stop
close(u)

! Internal files
rec = "xyz"
read(rec, '(a3,//)', iostat=ios) a
if (ios /= 0 .or. a /= "xyz") error stop
read(rec, '(a3,///)', iostat=ios) a
if (.not. is_iostat_end(ios)) error stop
read(rec(1), '(a3,30x)', iostat=ios) a
if (ios /= 0 .or. a /= "xyz") error stop
! X moves past the end of the record, and T goes back into it
rec(1) = "r1abc"
read(rec(1), '(a3,30x,t4,a1)', iostat=ios) a, b
if (ios /= 0 .or. a /= "r1a" .or. b /= "b") error stop
one = "xyz"
read(one, '(a3,/)', iostat=ios) a
if (.not. is_iostat_end(ios) .or. a /= "xyz") error stop
read(rec(1:1), '(/)', iostat=ios)
if (.not. is_iostat_end(ios)) error stop
! A scalar is one record, also with a newline in it
lines = "abc" // new_line("a") // "de"
read(lines, '(a3,//)', iostat=ios) a
if (ios /= 0 .or. a /= "abc") error stop

contains

    subroutine no_record(access, text)
    character(*), intent(in) :: access, text
    character(3) :: next
    integer :: v
    open(newunit=v, file="formatted_read_10.txt", status="replace", access="stream", form="unformatted")
    write(v) text
    close(v)
    open(newunit=v, file="formatted_read_10.txt", status="old", access=access, form="formatted")
    if (len(text) > 0) read(v, '(a3)') next
    read(v, '(x)', advance="no")
    read(v, '(9x)', advance="no", iostat=ios)
    if (ios /= 0) error stop
    read(v, '(2x,a3)', advance="no", iostat=ios) next
    if (.not. is_iostat_end(ios)) error stop
    rewind(v)
    if (len(text) > 0) read(v, '(a3)') next
    read(v, '(x)', iostat=ios)
    if (.not. is_iostat_end(ios)) error stop
    close(v, status="delete")
    end subroutine

    subroutine expect(s)
    character(*), intent(in) :: s
    character(3) :: next
    read(u, '(a3)') next
    if (next /= s) then
        print *, "expected ", s, ", got ", next
        error stop
    end if
    end subroutine

end program
