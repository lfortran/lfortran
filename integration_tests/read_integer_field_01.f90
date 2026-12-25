! Without IOSTAT= and ERR=, a field that is not an integer stops the program
program read_integer_field_01
implicit none
integer :: u, i, j
open(newunit=u, status="scratch")
write(u, "(a)") "   1x   2", "    3    4"
rewind(u)
read(u, "(2i5)") i, j
print *, "not stopped: ", i, j
end program
