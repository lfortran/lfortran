program cpp_err14
! A function-like macro called with too many arguments is an error
implicit none
#define ID(x) x
integer :: i
i = ID(1,2)
end program
