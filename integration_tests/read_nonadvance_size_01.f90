program read_nonadvance_size_01
! SIZE= is the number of characters that all the data edit descriptors of the
! statement transfer, without the blanks that pad a field.
implicit none
integer :: u, n, ios, i(3)
character(5) :: a, b

open(newunit=u, status='scratch', form='formatted')
write(u, '(a)') ' 1 2 3 4'
write(u, '(a)') 'abc'
rewind(u)

n = -1
read(u, '(3i2)', advance='no', size=n) i
if (n /= 6 .or. any(i /= [1, 2, 3])) error stop 1
read(u, '(i2)', advance='no', size=n) i(1)
if (n /= 2 .or. i(1) /= 4) error stop 2
read(u, '()')

! The record ends in the second field
read(u, '(a2,a5)', advance='no', iostat=ios, size=n) a, b
if (.not. is_iostat_eor(ios)) error stop 3
if (n /= 3 .or. a /= 'ab' .or. b /= 'c') error stop 4

! A field that PAD='NO' does not transfer is not counted
rewind(u)
read(u, '(i2,i4,i5)', advance='no', iostat=ios, size=n, pad='no') i
if (.not. is_iostat_eor(ios)) error stop 5
if (n /= 6 .or. i(1) /= 1) error stop 6

! The end of the file: nothing is transferred
read(u, '(a)')
n = -1
read(u, '(a)', advance='no', iostat=ios, size=n) a
if (.not. is_iostat_end(ios) .or. n /= 0) error stop 7
close(u)
end program
