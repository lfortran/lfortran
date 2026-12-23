program read_error_end_label_01
! An error in a READ with END= but no ERR= or IOSTAT= ends the program; the bad
! record must not be skipped.
implicit none
integer :: n
open(10, status='scratch', form='formatted')
write(10,'(a)') 'abc', '5'
rewind(10)
read(10,*,end=100) n
100 print *, "the READ did not end the program"
end program
