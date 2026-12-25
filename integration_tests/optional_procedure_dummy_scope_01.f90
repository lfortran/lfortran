! The interface body of an optional dummy procedure can name entities that are
! local to the procedure with the dummy argument.
module optional_procedure_dummy_scope_01_m
implicit none

interface run
    module procedure run_scalar
    module procedure run_array
end interface

contains

! `outer` and its own dummy argument `inner` are both optional
subroutine run_array(x, outer)
    integer, intent(inout) :: x(:)
    interface
        subroutine outer(y, inner)
            integer, intent(inout) :: y
            interface
                subroutine inner(z)
                    integer, intent(inout) :: z
                end subroutine
            end interface
            optional :: inner
        end subroutine
    end interface
    optional :: outer
    integer :: i
    do i = 1, size(x)
        call run(x(i), outer)
    end do
end subroutine

subroutine run_scalar(x, outer)
    integer, intent(inout) :: x
    interface
        subroutine outer(y, inner)
            integer, intent(inout) :: y
            interface
                subroutine inner(z)
                    integer, intent(inout) :: z
                end subroutine
            end interface
            optional :: inner
        end subroutine
    end interface
    optional :: outer
    if (present(outer)) then
        call outer(x)
        call outer(x, twice)
    else
        x = -1
    end if
end subroutine

subroutine twice(z)
    integer, intent(inout) :: z
    z = 2*z
end subroutine

subroutine add_one(y, inner)
    integer, intent(inout) :: y
    interface
        subroutine inner(z)
            integer, intent(inout) :: z
        end subroutine
    end interface
    optional :: inner
    y = y + 1
    if (present(inner)) call inner(y)
end subroutine

! Three levels
subroutine three_levels(x, a)
    integer, intent(inout) :: x
    interface
        subroutine a(x, b)
            integer, intent(inout) :: x
            interface
                subroutine b(x, c)
                    integer, intent(inout) :: x
                    interface
                        subroutine c(x)
                            integer, intent(inout) :: x
                        end subroutine
                    end interface
                    optional :: c
                end subroutine
            end interface
            optional :: b
        end subroutine
    end interface
    optional :: a
    if (present(a)) call a(x, add_one)
end subroutine

subroutine level_a(x, b)
    integer, intent(inout) :: x
    interface
        subroutine b(x, c)
            integer, intent(inout) :: x
            interface
                subroutine c(x)
                    integer, intent(inout) :: x
                end subroutine
            end interface
            optional :: c
        end subroutine
    end interface
    optional :: b
    x = 10*x
    if (present(b)) call b(x, twice)
end subroutine

! An abstract interface of the host
subroutine imported_interface(x, apply)
    integer, intent(inout) :: x
    abstract interface
        subroutine change(z)
            integer, intent(inout) :: z
        end subroutine
    end interface
    interface
        subroutine apply(y, f, g)
            import :: change
            integer, intent(inout) :: y
            procedure(change) :: f
            procedure(change), optional :: g
        end subroutine
    end interface
    optional :: apply
    if (present(apply)) then
        call apply(x, twice)
        call apply(x, twice, twice)
    end if
end subroutine

subroutine apply_both(y, f, g)
    integer, intent(inout) :: y
    procedure(twice) :: f
    procedure(twice), optional :: g
    y = y + 1
    call f(y)
    if (present(g)) call g(y)
end subroutine

! A derived type of the host, for an argument and for the result
subroutine imported_type(x, scale)
    integer, intent(inout) :: x
    type :: pair
        sequence
        integer :: a, b
    end type
    optional :: scale
    interface
        function scale(p) result(q)
            import :: pair
            type(pair), intent(in) :: p
            type(pair) :: q
        end function
    end interface
    type(pair) :: r
    r = pair(x, 1)
    if (present(scale)) r = scale(r)
    x = r%a + r%b
end subroutine

end module

function scale_pair(p) result(q)
    implicit none
    type :: pair
        sequence
        integer :: a, b
    end type
    type(pair), intent(in) :: p
    type(pair) :: q
    q = pair(3*p%a, 5*p%b)
end function

program optional_procedure_dummy_scope_01
use optional_procedure_dummy_scope_01_m
implicit none
interface
    function scale_pair(p) result(q)
        type :: pair
            sequence
            integer :: a, b
        end type
        type(pair), intent(in) :: p
        type(pair) :: q
    end function
end interface
integer :: x(2), n

x = [3, 5]
call run(x)
if (any(x /= -1)) error stop
x = [3, 5]
call run(x, add_one)
if (any(x /= [10, 14])) error stop

n = 3
call three_levels(n)
if (n /= 3) error stop
call three_levels(n, level_a)
if (n /= 62) error stop

n = 1
call imported_interface(n)
if (n /= 1) error stop
call imported_interface(n, apply_both)
if (n /= 20) error stop

n = 2
call imported_type(n)
if (n /= 3) error stop
call imported_type(n, scale_pair)
if (n /= 14) error stop
end program
