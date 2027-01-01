program read_error_record_02
! After a formatted READ that fails because of an invalid value, the next READ
! starts at the next record, as in GFortran.
implicit none
integer :: n, m, a(4), i, ios
integer(8) :: i8, ios8
character(10) :: key
character(2) :: c

open(10, status='scratch', form='formatted')

! Independent items
call put(' 1 2xx 4')
a = -1
read(10,'(4i2)',iostat=ios) n, a(1), a(2), a(3)
call check(ios)
if (n /= 1 .or. any(a /= [2, -1, -1, -1])) error stop 1

! The first and the last item
call put('xx 2 3 4')
read(10,'(4i2)',iostat=ios) n, m
call check(ios)
call put(' 1 2 3xx')
read(10,'(4i2)',iostat=ios) a
call check(ios)
call put(' 1 2 3 x')
read(10,'(4i2)',iostat=ios) a
call check(ios)

! An array and a section
call put(' 1xx 3 4 5 6')
a = -1
read(10,'(6i2)',iostat=ios) a
call check(ios)
if (a(1) /= 1 .or. a(3) /= -1 .or. a(4) /= -1) error stop 2
call put(' 1xx 3 4 5 6')
read(10,'(6i2)',iostat=ios) a(1:3)
call check(ios)

! Implied-do loops, also with a bound that the statement reads
call put(' 1xx 3 4 5 6')
n = 3
read(10,'(6i2)',iostat=ios) (a(i), i = 1, n)
call check(ios)
call put(' 3 1xx 3 4 5')
a = -1
read(10,'(6i2)',iostat=ios) n, (a(i), i = 1, n)
call check(ios)
if (n /= 3 .or. a(1) /= 1 .or. a(3) /= -1) error stop 3
call put(' 2 1xx 3 4 5')
m = -1
read(10,'(6i2)',iostat=ios) n, (a(i), i = 1, n), m
call check(ios)
if (m /= -1) error stop 4

! Another kind and another edit descriptor
call put('x.y  1 2')
read(10,'(i4,2i2)',iostat=ios) i8, n
call check(ios)
call put('q0 1 2')
read(10,'(z2,2i2)',iostat=ios) m, n
call check(ios)

! A field that ends with the record
call put(' 1 x')
read(10,'(i2,i8)',iostat=ios) n, m
call check(ios)

! The record of the error is not the first one of the statement
rewind(10)
write(10,'(a)') ' 1 2', ' 3xx 5', 'next 7', 'last 8'
rewind(10)
read(10,'(2i2)',iostat=ios) a
call check(ios)
if (any(a(1:3) /= [1, 2, 3])) error stop 5
rewind(10)
write(10,'(a)') ' 1 2', 'xx 4 5', 'next 7', 'last 8'
rewind(10)
read(10,'(i2,/,3i2)',iostat=ios) n, m
call check(ios)

! ADVANCE='NO': also after a READ that left the record open
call put(' 1xx 3 4')
read(10,'(4i2)',advance='no',iostat=ios) n, m
call check(ios)
call put(' 1xx 3 4')
read(10,'(i2)',advance='no',iostat=ios) n
if (ios /= 0) error stop 6
read(10,'(3i2)',advance='no',iostat=ios) a(1:2)
call check(ios)
call put(' 1xx 3 4')
read(10,'(i2)',advance='no') n
read(10,'(3i2)',iostat=ios) a(1:2)
call check(ios)

call put(' 3 1xx 3 4 5')
read(10,'(6i2)',advance='no',iostat=ios) n, (a(i), i = 1, n)
call check(ios)

! IOSTAT= of another kind
call put(' 3 1xx 3 4 5')
read(10,'(6i2)',iostat=ios8) n, (a(i), i = 1, n)
call check(int(ios8))
call put(' 1xx 3 4')
read(10,'(4i2)',iostat=ios8) n, m
call check(int(ios8))

! The field that fails is before one that was read
call put(' 1xx 3 4')
read(10,'(t7,i2,t3,2i2)',iostat=ios) n, m
call check(ios)
if (n /= 4) error stop 18

! The end of the record is not an error: the record is read to its end
call put(' 1 2')
read(10,'(i2)',advance='no',iostat=ios) n
read(10,'(a2)',advance='no',iostat=ios) c
if (ios /= 0 .or. c /= ' 2') error stop 7
read(10,'(a2)',advance='no',iostat=ios) c
if (.not. is_iostat_eor(ios)) error stop 8
call check(1)

! ERR= without IOSTAT=, and with END=
call put(' 1xx 3 4')
read(10,'(4i2)',err=100) n, m
error stop 9
100 call check(1)
call put(' 1xx 3 4')
read(10,'(4i2)',err=200,end=300) a
error stop 10
300 error stop 11
200 call check(1)

! An error in the last record, then the end of the file
call put('1')
read(10,'(a)') key
read(10,'(a)') key
read(10,'(2i2)',iostat=ios) n
if (ios <= 0) error stop 12
read(10,'(2i2)',iostat=ios) n
if (.not. is_iostat_end(ios)) error stop 13
close(10)

! Direct access: the next record is the one after the record of the error
open(10, status='scratch', form='formatted', access='direct', recl=8)
write(10,'(a)',rec=1) ' 1xx 3 4'
write(10,'(a)',rec=2) ' 5 6 7 8'
write(10,'(a)',rec=3) ' 1 2 3 4'
read(10,'(4i2)',rec=1,iostat=ios) n, m
if (ios <= 0) error stop 19
inquire(10,nextrec=i)
if (i /= 2) error stop 20
read(10,'(4i2)',rec=2,iostat=ios) a
if (ios /= 0 .or. any(a /= [5, 6, 7, 8])) error stop 21
close(10)
print *, "ok"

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
    character(4) :: k
    integer :: j
    if (stat <= 0) error stop 14
    read(10,'(a4,i2)') k, j
    if (k /= 'next' .or. j /= 7) error stop 15
    backspace(10)
    read(10,'(a4,i2)') k, j
    if (k /= 'next' .or. j /= 7) error stop 16
    read(10,'(a4,i2)') k, j
    if (k /= 'last' .or. j /= 8) error stop 17
    end subroutine

end program
