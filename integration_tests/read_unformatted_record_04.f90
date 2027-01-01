program read_unformatted_record_04
! The file ends before the trailing marker of its last record. A READ that gets
! all its values from this record is not at the end of the file.
implicit none
integer :: u, a(2), ios
character(*), parameter :: file = 'read_unformatted_record_04.dat'
open(newunit=u, file=file, access='stream', form='unformatted', &
    status='replace')
write(u) 8, 1, 2
close(u)
open(newunit=u, file=file, form='unformatted', status='old')
a = 0
read(u, iostat=ios) a
if (ios < 0) error stop 1
if (any(a /= [1, 2])) error stop 2
rewind(u)
read(u, end=10, err=20) a
go to 20
10 error stop 3
20 continue
close(u, status='delete')
print *, 'ok'
end program
