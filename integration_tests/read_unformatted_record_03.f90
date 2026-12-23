program read_unformatted_record_03
! A record that is too short is an error, which END= does not handle: the
! program ends and does not go on with the values of the next record.
implicit none
integer :: u, a(2)
open(newunit=u, status='scratch', form='unformatted')
write(u) 1
write(u) 2, 3
write(u) 4
rewind(u)
read(u, end=10) a
10 continue
print *, 'the READ did not end the program', a
end program
