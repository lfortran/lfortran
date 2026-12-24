module private_function_03_mod
implicit none
private
public :: i_to_c, sq, dsq, twice
contains
pure function i_to_c(n) result(s)
integer, intent(in) :: n
character(len=output_length(n)) :: s
s = repeat('x', len(s))
end function
pure function output_length(n) result(l)
integer, intent(in) :: n
integer :: l
l = n + 1
end function
pure function alen(n) result(l)
integer, intent(in) :: n
integer :: l
l = 2*n
end function
pure function dlen(n) result(l)
integer, intent(in) :: n
integer :: l
l = 3*n
end function
function sq(n) result(r)
integer, intent(in) :: n
real :: r(alen(n))
r = 1
end function
function dsq(n, a) result(r)
integer, intent(in) :: n
real, intent(in) :: a(dlen(n))
real :: r
r = sum(a)
end function
! The array is passed to a copy of the function for contiguous arguments
pure function doubled_size(a) result(l)
integer, intent(in) :: a(:)
integer :: l
l = 2*size(a)
end function
function twice(a) result(r)
integer, intent(in) :: a(:)
integer :: r(doubled_size(a))
r(:size(a)) = a
r(size(a)+1:) = a
end function
end module
