program include_08
! Free form: neither the INCLUDE files nor this file end with a newline
implicit none
include 'free.inc'
integer, external :: twice
if (twice(width) /= 12) error stop
print *, twice(width)
end program
include 'twice.inc'