program cpp_err13
! A function-like macro called with too few arguments is an error
implicit none
#define D(a,b) a b
integer :: i
i = D(1)
end program
