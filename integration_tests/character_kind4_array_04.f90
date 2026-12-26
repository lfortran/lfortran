! Constant arrays of character(kind=4), kept small for the ASR reference test.
program character_kind4_array_04
implicit none
character(2, 4), parameter :: a(2) = [character(2, 4) :: 4_'ab', char(945, 4)]
character(3, 4) :: b(2) = a//4_'!'
if (any(b /= [4_'ab!', char(945, 4)//4_' !'])) error stop
end program
