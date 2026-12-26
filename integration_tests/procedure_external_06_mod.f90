module procedure_external_06_mod
implicit none
private
type, public :: pair
    sequence
    integer :: first, second
end type
procedure() :: scale
real(8), pointer, public :: scale
character(4), pointer, public :: label => null()
procedure() :: label
public :: apply, choose
contains
real(8) function apply(f, x, missing)
procedure() :: f
real(8), pointer, optional :: f
real(8), intent(in) :: x, missing
apply = missing
if (present(f)) apply = f(x)
end function
subroutine choose(f, twice)
integer(8), pointer, intent(out) :: f
procedure() :: f
integer(8), external :: twice
f => twice
end subroutine
end module
