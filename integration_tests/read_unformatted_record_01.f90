program read_unformatted_record_01
! One unformatted sequential READ statement reads from exactly one record,
! whatever its items use of it.
implicit none
integer :: u, n, m, k, i, j, zero, ios
integer :: a(5), b(2, 2)
integer(1) :: i1
integer(2) :: i2
integer(8) :: i8
real :: r
real(8) :: d, da(2)
complex :: z
complex(8) :: zd
logical :: l
character(2) :: c2
character(4) :: s, t
character(6) :: long
character(2) :: sa(3)

zero = 0
open(newunit=u, status='scratch', form='unformatted')

! A zero-size item after the last value of the record
write(u) 0
write(u) 77
rewind(u)
a = 0
read(u) n, (a(i), i=1,n)
read(u) m
if (n /= 0 .or. m /= 77) error stop 1
rewind(u)
read(u) n, a(1:n)
read(u) m
if (m /= 77) error stop 2
rewind(u)
read(u) n, ((b(i, j), i=1,2), j=1,n)
read(u) m
if (m /= 77) error stop 3

! A statement whose items are all of size zero reads one record, also an
! empty one
rewind(u)
write(u) 1, 2
write(u)
write(u) 3
write(u) 4
rewind(u)
read(u) (a(i), i=1,zero)
read(u) ((b(i, j), i=1,2), j=1,zero)
read(u) m
if (m /= 3) error stop 4
rewind(u)
read(u) a(1:zero)
read(u) a(1:zero)
read(u) m
if (m /= 3) error stop 5
rewind(u)
read(u)
read(u)
read(u) m
if (m /= 3) error stop 6

! BACKSPACE after a READ of a part or all of a record
rewind(u)
read(u) m
backspace(u)
read(u) m, n
if (m /= 1 .or. n /= 2) error stop 7
backspace(u)
read(u) m
if (m /= 1) error stop 8
read(u)
read(u) m
read(u) m
if (m /= 4) error stop 9
read(u, iostat=ios) m
if (ios >= 0) error stop 10
backspace(u)
backspace(u)
read(u) m
if (m /= 4) error stop 11

! Reading past the end of the record is an error, and an item is not taken
! from the next record
rewind(u)
write(u) 'ab'
write(u) 'abcd'
write(u) 'zzzz'
write(u) 1, 2
write(u) 3, 4
rewind(u)
read(u, iostat=ios) s
if (ios <= 0) error stop 12
rewind(u)
read(u)
read(u, iostat=ios) s, t
if (ios <= 0) error stop 13
if (s /= 'abcd') error stop 14
rewind(u)
read(u)
read(u)
read(u) s
if (s /= 'zzzz') error stop 15
read(u, iostat=ios) m, n, k
if (ios <= 0) error stop 16
rewind(u)
read(u)
read(u, iostat=ios) long
if (ios <= 0) error stop 17
rewind(u)
read(u)
read(u)
read(u, iostat=ios) sa
if (ios <= 0) error stop 18

! Every type as the last item of a record, followed by an empty item
rewind(u)
write(u) 1_1
write(u) 2_2
write(u) 3_8
write(u) 4.5
write(u) 5.5d0
write(u) (6.0, 7.0)
write(u) (8.0d0, 9.0d0)
write(u) .true.
write(u) 'xy'
write(u) 1.5d0, 2.5d0
write(u) 'ab', 'cd', 'ef'
write(u) 99
rewind(u)
read(u) i1, (a(i), i=1,zero)
read(u) i2, (a(i), i=1,zero)
read(u) i8, (a(i), i=1,zero)
read(u) r, (a(i), i=1,zero)
read(u) d, (a(i), i=1,zero)
read(u) z, (a(i), i=1,zero)
read(u) zd, (a(i), i=1,zero)
read(u) l, (a(i), i=1,zero)
read(u) c2, (a(i), i=1,zero)
read(u) da, (a(i), i=1,zero)
read(u) sa, (a(i), i=1,zero)
read(u) m
if (i1 /= 1 .or. i2 /= 2 .or. i8 /= 3) error stop 19
if (abs(r - 4.5) > 1e-6 .or. abs(d - 5.5d0) > 1d-12) error stop 20
if (abs(z - (6.0, 7.0)) > 1e-6) error stop 21
if (abs(zd - (8.0d0, 9.0d0)) > 1d-12) error stop 22
if (.not. l) error stop 23
if (c2 /= 'xy') error stop 24
if (any(abs(da - [1.5d0, 2.5d0]) > 1d-12)) error stop 25
if (sa(1) /= 'ab' .or. sa(2) /= 'cd' .or. sa(3) /= 'ef') error stop 26
if (m /= 99) error stop 27
close(u)

! A READ that does not use the whole record ignores its missing end
open(newunit=u, file='read_unformatted_record_01_end.dat', form='unformatted', &
    access='stream', status='replace')
write(u) 8, 1, 2
close(u)
open(newunit=u, file='read_unformatted_record_01_end.dat', form='unformatted', status='old')
m = 0
read(u) m
if (m /= 1) error stop 28
rewind(u)
read(u)
close(u, status='delete')
open(newunit=u, file='read_unformatted_record_01_end.dat', form='unformatted', &
    access='stream', status='replace')
write(u) 0
close(u)
open(newunit=u, file='read_unformatted_record_01_end.dat', form='unformatted', status='old')
read(u)
close(u, status='delete')
print *, 'ok'
end program
