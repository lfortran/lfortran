! `procedure(real) :: f` and `procedure() :: f` without POINTER declare an
! external procedure (the same as `real, external :: f` and `external :: f`),
! which can be called, passed on and pointed to (#16242, #12829, #12923).
module procedure_external_01_m
implicit none
private
procedure(real) :: twice
procedure(), public :: bump
procedure(integer), public :: icount
public :: via_module, use_in_block
contains
real function via_module(x)
real, intent(in) :: x
via_module = twice(x)
end function
real function use_in_block(x)
real, intent(in) :: x
block
  procedure(double precision) :: dtwice
  procedure(double precision), pointer :: p
  p => dtwice
  use_in_block = real(p(real(x, 8)) + dtwice(1d0))
end block
end function
end module
program procedure_external_01
use procedure_external_01_m
implicit none
procedure(character(5)) :: word
procedure(character) :: letter
procedure(logical) :: ispos
procedure(complex(8)) :: cz
real :: x
x = 1
call bump(x)
if (x /= 2) error stop 1
if (via_module(3.) /= 6) error stop 2
if (use_in_block(2.) /= 6) error stop 3
if (word(2) /= "bbbbb") error stop 5
if (letter(3) /= "c" .or. len(letter(3)) /= 1) error stop 6
if (.not. ispos(1.)) error stop 7
if (cz(1d0) /= (1d0, 2d0)) error stop 8
if (icount(1) /= 2) error stop 9
if (inner(1.) /= 2) error stop 10
call shadow
call pass_and_point
print *, "ok"
contains
subroutine pass_and_point
procedure() :: apply, bump
procedure(), pointer :: q
procedure() :: typed_after
real :: typed_after
real :: y
y = 1
call apply(bump, y)
if (y /= 2) error stop 13
q => bump
call q(y)
if (y /= 3) error stop 14
if (typed_after(y) /= 30) error stop 15
end subroutine
real function inner(y)
real, intent(in) :: y
procedure(real) :: twice
inner = applyf(twice, y)
end function
real function applyf(f, y)
procedure(real) :: f
real, intent(in) :: y
applyf = f(y)
end function
subroutine shadow
character(3) :: word
real :: ispos
word = "abc"
ispos = 2.5
if (word /= "abc" .or. ispos /= 2.5) error stop 12
end subroutine
end program
real function twice(x)
real, intent(in) :: x
twice = 2*x
end function
double precision function dtwice(x)
double precision, intent(in) :: x
dtwice = 2*x
end function
subroutine apply(s, x)
external :: s
real, intent(inout) :: x
call s(x)
end subroutine
real function typed_after(x)
real, intent(in) :: x
typed_after = 10*x
end function
subroutine bump(x)
real, intent(inout) :: x
x = x + 1
end subroutine
integer function icount(i)
integer, intent(in) :: i
icount = i + 1
end function
character(5) function word(i)
integer, intent(in) :: i
word = repeat(achar(96+i), 5)
end function
character function letter(i)
integer, intent(in) :: i
letter = achar(96+i)
end function
logical function ispos(x)
real, intent(in) :: x
ispos = x > 0
end function
complex(8) function cz(d)
real(8), intent(in) :: d
cz = cmplx(d, 2*d, 8)
end function
