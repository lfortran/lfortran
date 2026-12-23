program read_error_record_01
! A list-directed or unformatted READ that fails with an error leaves the file
! positioned after the record in which the error occurred.
implicit none
integer :: n, a(3), i, ios
integer(1) :: i1
integer(2) :: i2
integer(8) :: i8, ios8
real :: r
double precision :: d
logical :: l, la(2)
complex :: z
complex(kind(1d0)) :: zd
character(40) :: msg

open(10, status='scratch', form='formatted')
call put('abc 1 2')
read(10,*,iostat=ios) n
call check(ios)
call put('abc 1 2')
read(10,*,iostat=ios) i1
call check(ios)
call put('abc 1 2')
read(10,*,iostat=ios) i2
call check(ios)
call put('abc, 1 2')
read(10,*,iostat=ios) i8
call check(ios)
call put('abc 1 2')
read(10,*,iostat=ios) r
call check(ios)
call put('abc/ 1 2')
read(10,*,iostat=ios) d
call check(ios)
call put('xyz 1 2')
read(10,*,iostat=ios) l
call check(ios)

! Complex values, also ones that end with the record
call put('(1.0 2.0) 1 2')
read(10,*,iostat=ios) z
call check(ios)
call put('(1.0 2.0) 1 2')
read(10,*,iostat=ios) zd
call check(ios)
call put('abc def 1 2')
read(10,*,iostat=ios) z
call check(ios)
call put('abc')
read(10,*,iostat=ios) z
call check(ios)
call put('1.0')
read(10,*,iostat=ios) zd
call check(ios)

! The record of the error is not the first one of the statement
rewind(10)
write(10,'(a)') '1 2', '3x 4 5', 'next 7', 'last 8'
rewind(10)
read(10,*,iostat=ios) a
call check(ios)
if (any(a(1:2) /= [1, 2])) error stop 1

! Arrays, an implied-do list, and an error in the last item
call put('1 x 3 4 5')
read(10,*,iostat=ios) a
call check(ios)
call put('T x F T')
read(10,*,iostat=ios) la
call check(ios)
call put('1 2 x 4 5')
read(10,*,iostat=ios) (a(i), i = 1, 3)
call check(ios)
call put('1 2.5 x 4 5')
read(10,*,iostat=ios) n, r, i8
call check(ios)
if (n /= 1 .or. r /= 2.5) error stop 2

! An error in a repeated value
call put('2*1 3*x 4')
read(10,*,iostat=ios) a
call check(ios)

! IOSTAT= of another kind, IOMSG=, and ERR= without IOSTAT=
call put('abc 1 2')
msg = ' '
read(10,*,iostat=ios8,iomsg=msg) n
call check(int(ios8))
if (msg == ' ') error stop 3
call put('abc 1 2')
read(10,*,err=100) n
error stop 4
100 call check(1)

! An error in the last record, then the end of the file
call put('1')
read(10,*) msg
read(10,*) msg
read(10,*,iostat=ios) n
if (ios <= 0) error stop 5
read(10,*,iostat=ios) n
if (ios /= -1) error stop 6
close(10)

! Unformatted: more values than the record has
open(10, status='scratch', form='unformatted')
write(10) 1, 2
write(10) 3, 4
rewind(10)
read(10,iostat=ios) a
if (ios <= 0) error stop 7
read(10,iostat=ios) n
if (ios /= 0 .or. n /= 3) error stop 8
read(10,iostat=ios) n
if (ios /= -1) error stop 9
close(10)

contains

    subroutine put(record)
    character(*), intent(in) :: record
    rewind(10)
    write(10,'(a)') record, 'next 7', 'last 8'
    rewind(10)
    end subroutine

    ! After the failed READ the next record is 'next 7', also after BACKSPACE.
    subroutine check(stat)
    integer, intent(in) :: stat
    character(10) :: key
    integer :: m
    if (stat <= 0) error stop 10
    read(10,*) key, m
    if (key /= 'next' .or. m /= 7) error stop 11
    backspace(10)
    read(10,*) key, m
    if (key /= 'next' .or. m /= 7) error stop 12
    read(10,*) key, m
    if (key /= 'last' .or. m /= 8) error stop 13
    end subroutine

end program
