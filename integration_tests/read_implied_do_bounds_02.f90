! READ with (a(i), i=1,n) that reads past the end of the array: a run-time error
program read_implied_do_bounds_02
implicit none
integer :: u, i, n, a(4), b(4)
open(newunit=u, status="scratch", form="unformatted")
write(u) 5, 1, 2, 3, 4, 5
rewind(u)
a = 0; b = 0
read(u) n, (a(i), i=1,n)
print *, n, a, b
end program
