program read_nonadvance_eor_05
! An end-of-record condition in a READ with ADVANCE='NO' ends the statement:
! the later items keep their values and the file is positioned after the
! record.
implicit none
character(5) :: a, b
character(1) :: c(4)
integer :: u, ios, n, i(4)
logical :: l
real :: x

open(newunit=u, status='scratch', form='formatted')
write(u, '(a)') 'abc'
write(u, '(a)') 'XYZ'
write(u, '(a)') '101'
write(u, '(a)') 'second'
write(u, '(a)') 'pq'
write(u, '(a)') 'last'
rewind(u)

b = 'zzzzz'
read(u, '(a5,a5)', advance='no', iostat=ios) a, b
if (.not. is_iostat_eor(ios)) error stop 1
if (a /= 'abc') error stop 2
if (b /= 'zzzzz') error stop 3
read(u, '(a)') a
if (a /= 'XYZ') error stop 4

! T cannot go back into the record after its end
i = -1
read(u, '(3i2,t3,i2)', advance='no', iostat=ios, size=n) i(1), i(2), i(3), i(4)
if (.not. is_iostat_eor(ios)) error stop 5
if (any(i /= [10, 1, -1, -1])) error stop 6
read(u, '(a)') a
if (a /= 'secon') error stop 7

! The elements of an array, and items of other types
c = '-'
l = .true.
x = 1.5
read(u, '(4a1,l1,f4.1)', advance='no', iostat=ios) c, l, x
if (.not. is_iostat_eor(ios)) error stop 8
if (any(c /= ['p', 'q', ' ', '-'])) error stop 9
if (.not. l .or. x /= 1.5) error stop 10
read(u, '(a)') a
if (a /= 'last') error stop 11
close(u)
end program
