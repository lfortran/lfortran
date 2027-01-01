module procedure_pointer_keyword_04_mod
! Keyword arguments in a function reference through a procedure pointer
! component with a passed-object dummy: the passed object is not one of the
! arguments that have to be written.
implicit none

type :: gauge_t
    integer :: level = 7
    procedure(reading), pointer :: read_first => null()
    procedure(reading_last), pointer, pass(self) :: read_last => null()
    procedure(reading_free), pointer, nopass :: read_free => null()
end type

abstract interface
    integer function reading(self, scale, offset)
        import gauge_t
        class(gauge_t), intent(in) :: self
        integer, optional, intent(in) :: scale, offset
    end function
    integer function reading_last(scale, offset, self)
        import gauge_t
        integer, intent(in) :: scale
        integer, optional, intent(in) :: offset
        class(gauge_t), intent(in) :: self
    end function
    integer function reading_free(scale, offset)
        integer, optional, intent(in) :: scale, offset
    end function
end interface

contains

    integer function first_impl(self, scale, offset) result(r)
        class(gauge_t), intent(in) :: self
        integer, optional, intent(in) :: scale, offset
        r = self%level
        if (present(scale)) r = r * scale
        if (present(offset)) r = r + offset
    end function

    integer function last_impl(scale, offset, self) result(r)
        integer, intent(in) :: scale
        integer, optional, intent(in) :: offset
        class(gauge_t), intent(in) :: self
        r = self%level * scale
        if (present(offset)) r = r - offset
    end function

    integer function free_impl(scale, offset) result(r)
        integer, optional, intent(in) :: scale, offset
        r = 100
        if (present(scale)) r = r * scale
        if (present(offset)) r = r + offset
    end function

end module

program procedure_pointer_keyword_04
use procedure_pointer_keyword_04_mod
implicit none
type :: panel_t
    type(gauge_t) :: gauge
end type
type(gauge_t) :: g
type(panel_t) :: panel

g%read_first => first_impl
g%read_last => last_impl
g%read_free => free_impl

if (g%read_first() /= 7) error stop
if (g%read_first(2, 1) /= 15) error stop
if (g%read_first(offset=1) /= 8) error stop
if (g%read_first(scale=2) /= 14) error stop
if (g%read_first(offset=1, scale=3) /= 22) error stop
if (g%read_first(2, offset=5) /= 19) error stop

if (g%read_last(3) /= 21) error stop
if (g%read_last(scale=3) /= 21) error stop
if (g%read_last(offset=1, scale=3) /= 20) error stop
if (g%read_last(3, offset=2) /= 19) error stop

if (g%read_free(offset=4) /= 104) error stop
if (g%read_free(scale=2) /= 200) error stop
if (g%read_free(2, offset=4) /= 204) error stop

panel%gauge = g
panel%gauge%level = 10
if (panel%gauge%read_first(offset=1) /= 11) error stop
if (panel%gauge%read_last(offset=1, scale=2) /= 19) error stop
print *, "ok"
end program
