! Without IOSTAT= and ERR=, a field that is not a hexadecimal number stops the
! program
program read_integer_field_02
implicit none
character(8) :: line = "  1F  1X"
integer :: i, j
read(line, "(2z4)") i, j
print *, "not stopped: ", i, j
end program
