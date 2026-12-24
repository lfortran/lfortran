subroutine double_it(x)
implicit none
integer, intent(inout) :: x
x = 2*x
end subroutine

subroutine double_real(x)
implicit none
real, intent(inout) :: x
x = 2*x
end subroutine
