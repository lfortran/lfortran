program read_formatted_type_mismatch_02
! An array item whose type its edit descriptor cannot read is an error, which
! ends the program without IOSTAT= and ERR=
implicit none
real :: r(2)
character(4) :: s
s = " 1 2"
r = -1
read(s, '(2i2)') r
print *, r
end program
