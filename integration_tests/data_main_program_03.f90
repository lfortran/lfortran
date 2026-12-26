program data_main_program_03
! The values of character and derived-type arrays are static data, not one
! assignment for each element. The LLVM reference output checks this.
implicit none
type :: point
    integer :: i, j
end type
character(2) :: words(3)
type(point) :: points(3)
data words /3*"x"/, points /3*point(1, 2)/
if (words(1) /= "x" .or. words(3) /= "x") error stop 1
if (points(1)%i /= 1 .or. points(3)%j /= 2) error stop 2
end program
