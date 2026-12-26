program read_array_char_eof_02
! The end of the file without IOSTAT= ends the program with an error
implicit none
character(3) :: s(4)
integer :: u
open(newunit=u, status="scratch", form="unformatted", access="stream")
write(u) "abcdef"
rewind(u)
read(u) s
print *, "the end of the file did not stop the program"
end program
