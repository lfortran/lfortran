program print_logical_cpp_01
implicit none
logical :: l, f
logical(8) :: l8
integer :: i
l = .true.
f = .false.
l8 = .true.
i = 3
print *, l
print *, f
print *, l, 5
print *, l, f, l
print *, l8, i > 2, .not. l
write(*, *) f
write(6, *) i == 3
if (.not. l .or. f .or. .not. l8) error stop
end program
