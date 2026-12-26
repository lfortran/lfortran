program read_pad_no_eor_02
! PAD='NO' in the READ statement: a record that is too short is an end of
! record, which ends the program with an error without IOSTAT= and EOR=, also
! with ERR=
implicit none
integer :: u
character(9) :: c
open(newunit=u, status="scratch")
write(u, "(a)") "first rec", "ab", "second record"
rewind(u)
read(u, "(a9)", err=10, pad="no") c
if (c /= "first rec") stop
read(u, "(a9)", err=10, pad="no") c
10 print *, "the end of the record did not stop the program: ", c
end program
