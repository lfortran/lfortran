program write_57
! List-directed write continuing a record left open by a non-advancing write
! must emit its leading blank before the output items, while explicit-format
! writes and empty list-directed writes must not.
implicit none
integer :: u, n, ios
integer :: empty(0)
character(len=40) :: buf
character(len=3) :: adv

open(newunit=u, file="write_57.txt", status="replace", form="formatted")

! Single character item after advance='no' (pFUnit XmlPrinter shape)
write(u, '(a)', advance='no') 'abc'
write(u, *) '"/>'

! Multiple non-advancing writes followed by list-directed write
write(u, '(a)', advance='no') 'a'
write(u, '(a)', advance='no') 'b'
write(u, *) 'cd'

! Numeric list-directed item after advance='no'
write(u, '(a)', advance='no') 'val:'
write(u, *) 42

! Explicit format after advance='no' must NOT insert a blank
write(u, '(a)', advance='no') 'ab'
write(u, '(a)') 'cd'

! Empty list-directed write after advance='no' must NOT insert a blank
write(u, '(a)', advance='no') 'ab'
write(u, *)

! Zero-size array list-directed write after advance='no' must NOT insert a blank
write(u, '(a)', advance='no') 'ab'
write(u, *) empty

! Runtime advance='no' variable
adv = 'no'
write(u, '(a)', advance=adv) 'rx'
write(u, *) 'ry'

close(u)

open(newunit=u, file="write_57.txt", status="old", form="formatted")

call check_exact(u, 'abc "/>')
call check_exact(u, 'ab cd')

! Numeric item: width is processor-dependent, but must have a blank after 'val:'
buf = '?'
read(u, '(a)', advance='no', size=n, iostat=ios) buf
if (n < 7) error stop 10
if (buf(1:5) /= 'val: ') error stop 11
if (trim(adjustl(buf(6:n))) /= '42') error stop 12

call check_exact(u, 'abcd')
call check_exact(u, 'ab')
call check_exact(u, 'ab')
call check_exact(u, 'rx ry')

close(u, status="delete")

! Also exercise stdout (unit *) with write(*,*) and print *
write(*, '(a)', advance='no') 'ab'
write(*, *) 'cd'
write(*, '(a)', advance='no') 'ef'
print *, 'gh'

contains

    subroutine check_exact(unit, expected)
        integer, intent(in) :: unit
        character(len=*), intent(in) :: expected
        character(len=40) :: line
        integer :: len_read, stat
        line = '?'
        read(unit, '(a)', advance='no', size=len_read, iostat=stat) line
        if (len_read /= len(expected)) error stop 1
        if (line(1:len_read) /= expected) error stop 2
    end subroutine

end program write_57
