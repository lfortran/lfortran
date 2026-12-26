! The length of a substring whose bounds are far apart must not overflow, and
! substrings nested in the bounds of each other must not repeat the length
! expression, which made the compile time exponential in the depth.
program string_section_zero_len_02
implicit none
character(10) :: a = "ccccefghij"
character(:), allocatable :: d
integer :: i, j
i = 5
j = -huge(1)
if (len(a(i:j)) /= 0) error stop
if (len(a(i:j) // "x") /= 1) error stop
d = a(i:j) // "x"
if (len(d) /= 1) error stop
if (d /= "x") error stop
i = 1
j = 9
d = a(index(a(index(a(index(a(index(a(index(a(index(a(index(a(index( &
    a(i:j),"c"):j),"c"):j),"c"):j),"c"):j),"c"):j),"c"):j),"c"):j),"c"):j) // "x"
if (len(d) /= 10) error stop
if (d /= "ccccefghix") error stop
print *, d
end program
