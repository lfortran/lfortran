real function twice(x)
real, intent(in) :: x
twice = 2*x
end function
subroutine bump(x)
real, intent(inout) :: x
x = x + 1
end subroutine
subroutine apply(s, x)
external :: s
real, intent(inout) :: x
call s(x)
end subroutine
! `procedure() :: f` under implicit typing: subroutines and functions defined
! before and after, also with a type declaration (#12829, #15437).
program procedure_external_03
procedure() :: bump, twice, apply
procedure(), pointer :: q
real :: twice, x, y
x = 1
call apply(bump, x)
if (x /= 2) error stop 1
q => bump
call q(x)
if (x /= 3) error stop 2
if (twice(x) /= 6) error stop 3
call host
call local_type_first(y)
if (y /= 16) error stop 6
print *, "ok"
contains
subroutine host
procedure(), pointer :: q
q => bump
call q(x)
if (x /= 4) error stop 4
if (twice(x) /= 8) error stop 5
end subroutine
end program
subroutine local_type_first(y)
real :: sq
procedure() :: sq
real :: y
y = sq(4.0)
end subroutine
real function sq(x)
real :: x
sq = x * x
end function
