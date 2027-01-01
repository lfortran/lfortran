! Without IOSTAT= and ERR=, a field that is not a real number stops the program
program read_real_field_02
implicit none
integer :: u
real :: a(4)
open(newunit=u, status="scratch")
write(u, "(a)") "  1.0  2.x", "  3.0  4.0", "  5.0  6.0"
rewind(u)
read(u, "(2f5.0)") a
print *, "not stopped: ", a
end program
