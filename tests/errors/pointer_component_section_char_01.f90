program pointer_component_section_char_01
implicit none
type :: item
  character(3) :: code
  integer :: count
end type
type(item), target :: stock(3)
stock = [item("aaa", 1), item("bbb", 2), item("ccc", 3)]
associate (codes => stock(2:3)%code)
  print *, codes(2)
end associate
end program
