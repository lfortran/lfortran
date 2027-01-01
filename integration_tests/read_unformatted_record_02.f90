program read_unformatted_record_02
! After an unformatted READ that uses up the last record and fails, WRITE and
! ENDFILE leave that record in the file, and BACKSPACE goes back to it.
implicit none
integer :: u, m, n, ios
open(newunit=u, status='scratch', form='unformatted')
write(u) 1
write(u) 2, 3
write(u) 4
rewind(u)
read(u)
read(u)
m = 0
read(u, iostat=ios) m, n
if (ios <= 0) error stop 1
if (m /= 4) error stop 2
write(u) 5, 6
rewind(u)
read(u) m
if (m /= 1) error stop 3
read(u) m, n
if (m /= 2 .or. n /= 3) error stop 4
read(u) m
if (m /= 4) error stop 5
read(u) m, n
if (m /= 5 .or. n /= 6) error stop 6
read(u, iostat=ios) m
if (ios >= 0) error stop 7

rewind(u)
read(u)
read(u)
read(u, iostat=ios) m, n
if (ios <= 0) error stop 8
m = 0
backspace(u)
read(u) m
if (m /= 4) error stop 9
backspace(u)
read(u, iostat=ios) m, n
if (ios <= 0) error stop 10
endfile(u)
rewind(u)
read(u)
read(u)
m = 0
read(u) m
if (m /= 4) error stop 11
read(u, iostat=ios) m
if (ios >= 0) error stop 12
close(u)
print *, 'ok'
end program
