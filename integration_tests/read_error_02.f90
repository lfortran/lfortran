program read_error_02
! An error in a READ with END= but no ERR= or IOSTAT= ends the program: the
! statement does not continue with the next record.
implicit none
integer :: u
integer(8) :: k
open(newunit=u, status='scratch', form='unformatted')
write(u) 1
write(u) 2_8
rewind(u)
read(u, end=10) k
print *, 'the error is lost', k
10 continue
end program
