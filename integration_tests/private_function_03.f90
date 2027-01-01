program private_function_03
use private_function_03_mod, only: i_to_c, sq, dsq, twice
implicit none
real :: x(6), y(4)
if (len(i_to_c(3)) /= 4) error stop
if (i_to_c(2) /= "xxx") error stop
y = sq(2)
if (size(sq(3)) /= 6) error stop
if (any(y /= 1)) error stop
x = 2
if (dsq(2, x) /= 12) error stop
if (any(twice([1, 2]) /= [1, 2, 1, 2])) error stop
end program
