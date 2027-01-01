program assign_format_03
! ASSIGN of a FORMAT label to an equivalenced, a pointer and an allocatable
! variable, used as a format
implicit none
integer :: n, m
integer, pointer :: p
integer, allocatable :: a
equivalence (n, m)
character(10) :: s

assign 10 to n
write(s, n) 5
if (s /= "eq   5") error stop
assign 20 to m
write(s, m) 6
if (s /= "pt   6") error stop

allocate(p, a)
assign 20 to p
write(s, p) 7
if (s /= "pt   7") error stop
assign 30 to a
write(s, fmt=a) 8
if (s /= "al   8") error stop
print a, 9
deallocate(p, a)

10 format ("eq", i4)
20 format ("pt", i4)
30 format ("al", i4)
end program
