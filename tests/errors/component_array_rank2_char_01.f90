program component_array_rank2_char_01
implicit none
type :: t
  character(len=3) :: c
  integer :: k
end type
type(t) :: a(2,2)
a%c = "abc"
associate (c => a%c)
  print *, c(2,2)
end associate
end program
