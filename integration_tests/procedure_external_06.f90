! Procedure pointers declared by `procedure() :: f` and a type declaration with
! POINTER: in a module used from another file, as dummy arguments, saved,
! initialized, in a BLOCK and with a result of derived type (#21645).
program procedure_external_06
use procedure_external_06_mod, only: scale, label, apply, choose, pair
implicit none
real(8), external :: triple
integer(8), external :: twice
character(4), external :: word
type(pair), external :: make_pair
procedure(real(8)), pointer :: q
procedure(integer(8)), pointer :: chosen
real, target :: shadowed
type(pair) :: v
if (associated(label)) error stop 1
label => word
if (label(2) // "." /= "bbbb.") error stop 2
scale => triple
if (scale(1.5d0) /= 4.5d0) error stop 3
q => scale
if (q(2d0) /= 6d0) error stop 4
if (apply(q, 3d0, -1d0) /= 9d0) error stop 5
if (apply(missing=-1d0, x=3d0) /= -1d0) error stop 6
call choose(chosen, twice)
if (chosen(4) /= 8) error stop 7
call remember(1)
call remember(2)
shadowed = 7
call hide_host_variable()
if (v%first /= 5 .or. v%second /= 6) error stop 9
call hide_in_block()
if (v%first /= 7 .or. v%second /= 8) error stop 12
if (shadowed /= 7) error stop 10
print *, "ok"
contains
subroutine remember(step)
integer, intent(in) :: step
procedure() :: kept
integer(8), pointer, save :: kept
if (step == 1) kept => twice
if (kept(step) /= 2*step) error stop 11
end subroutine

! In the main program, GFortran 15 takes the name in the BLOCK for an external
! procedure.
subroutine hide_host_variable()
procedure() :: shadowed
type(pair), pointer :: shadowed => null()
if (associated(shadowed)) error stop 8
shadowed => make_pair
v = shadowed(5)
end subroutine

subroutine hide_in_block()
block
    procedure() :: shadowed
    type(pair), pointer :: shadowed
    shadowed => make_pair
    v = shadowed(7)
end block
end subroutine
end program

real(8) function triple(x)
implicit none
real(8), intent(in) :: x
triple = 3*x
end function

integer(8) function twice(i)
implicit none
integer, intent(in) :: i
twice = 2*i
end function

character(4) function word(i)
implicit none
integer, intent(in) :: i
word = repeat(achar(96 + i), 4)
end function

function make_pair(i)
use procedure_external_06_mod, only: pair
implicit none
integer, intent(in) :: i
type(pair) :: make_pair
make_pair%first = i
make_pair%second = i + 1
end function
