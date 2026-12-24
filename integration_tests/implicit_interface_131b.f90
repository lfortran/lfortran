integer function nshift(i, n)
implicit none
integer, intent(in) :: i, n
nshift = ishft(i, -n)
end function

double precision function dhalf(i)
implicit none
integer, intent(in) :: i
dhalf = i/2.0d0
end function

double precision function dquart(i)
implicit none
integer, intent(in) :: i
dquart = i/4.0d0
end function

complex function zpair(i)
implicit none
integer, intent(in) :: i
zpair = cmplx(i, -i)
end function

real function third(i)
implicit none
integer, intent(in) :: i
third = i/3.0
end function

integer function icount(i)
implicit none
integer, intent(in) :: i
icount = i + 1
end function
