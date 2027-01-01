program read_implied_do_count_02
! The second element of the loop is past the end of the array
implicit none
integer :: a(12), i, m
character(20) :: c = "11 12 13"
a = 0
m = huge(1)/2
read(c, *) (a(i), i=1,huge(1)-1,m)
print *, "out of bounds subscript accepted", a(1)
end program
