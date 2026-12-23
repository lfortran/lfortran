module procedure_pointer_implicit_arg_01_mod
! Procedure pointers with an explicit interface passed to procedure pointer
! dummies with an implicit interface, and the other way round. The dummy is
! associated with the pointer itself, in a CALL and in a function reference
implicit none

abstract interface
    subroutine count_iface(n)
        integer, intent(inout) :: n
    end subroutine
end interface

type :: holder
    procedure(count_iface), pointer, nopass :: p => null()
end type

procedure(count_iface), pointer :: module_pointer => null()

contains

    subroutine run(n, step, show)
        integer, intent(inout) :: n
        procedure(), pointer, intent(in) :: step, show
        call step(n)
        call show(n, 2)
    end subroutine

    subroutine run_explicit(n, step)
        integer, intent(inout) :: n
        procedure(count_iface), pointer, intent(in) :: step
        call step(n)
    end subroutine

    subroutine forward(n, step)
        integer, intent(inout) :: n
        procedure(count_iface), pointer, intent(in) :: step
        call run_one(n, step)
    end subroutine

    subroutine run_one(n, step)
        integer, intent(inout) :: n
        procedure(), pointer, intent(in) :: step
        if (associated(step)) call step(n)
    end subroutine

    integer function run_function(n, step)
        integer, intent(in) :: n
        procedure(), pointer, intent(in) :: step
        integer :: k
        k = n
        if (associated(step)) call step(k)
        run_function = k
    end function

    subroutine change(step)
        procedure(), pointer, intent(inout) :: step
        if (.not. associated(step, add_one)) error stop 20
        step => add_ten
    end subroutine

    subroutine set(step)
        procedure(), pointer, intent(out) :: step
        step => add_one
    end subroutine

    subroutine change_explicit(step)
        procedure(count_iface), pointer :: step
        nullify(step)
    end subroutine

    integer function change_function(step)
        procedure(), pointer, intent(inout) :: step
        step => add_one
        change_function = 7
    end function

    integer function count_present(step)
        procedure(), pointer, intent(in), optional :: step
        count_present = 0
        if (present(step)) then
            count_present = 1
            if (associated(step)) call step(count_present)
        end if
    end function

    subroutine forward_optional(k, step)
        integer, intent(out) :: k
        procedure(count_iface), pointer, intent(in), optional :: step
        call present_sub(k, step)
        if (k /= count_present(step)) error stop 21
    end subroutine

    subroutine present_sub(k, step)
        integer, intent(out) :: k
        procedure(), pointer, intent(in), optional :: step
        k = count_present(step)
    end subroutine

    subroutine add_one(n)
        integer, intent(inout) :: n
        n = n + 1
    end subroutine

    subroutine add_ten(n)
        integer, intent(inout) :: n
        n = n + 10
    end subroutine

    subroutine times(n, k)
        integer, intent(inout) :: n
        integer, intent(in) :: k
        n = n*k
    end subroutine

end module

program procedure_pointer_implicit_arg_01
use procedure_pointer_implicit_arg_01_mod
implicit none
procedure(add_one), pointer :: one
procedure(times), pointer :: mult
procedure(), pointer :: unknown
type(holder) :: h, steps(3)
integer :: n, i, k(3)

! Explicit interface to implicit interface, two pointers in one call
n = 3
one => add_one
mult => times
call run(n, one, mult)
if (n /= 8) error stop 1

! The pointer is evaluated at each call
n = 0
do i = 1, 4
    if (mod(i, 2) == 0) then
        one => add_ten
    else
        one => add_one
    end if
    call run_one(n, one)
end do
if (n /= 22) error stop 2

! A disassociated pointer stays disassociated
n = 5
nullify(one)
call run_one(n, one)
if (n /= 5) error stop 3

! Implicit interface to explicit interface
unknown => add_ten
call run_explicit(n, unknown)
if (n /= 15) error stop 4

! From a dummy, a module variable and a component
one => add_one
call forward(n, one)
if (n /= 16) error stop 5
module_pointer => add_ten
call run_one(n, module_pointer)
if (n /= 26) error stop 6
h%p => add_one
call run_one(n, h%p)
if (n /= 27) error stop 7

! Function references, also in the condition of a loop
one => add_ten
if (run_function(1, one) + run_function(2, one) /= 23) error stop 8
n = 0
do while (run_function(n, one) < 13)
    n = n + 1
    if (n == 2) one => add_one
end do
if (n /= 12) error stop 9

! The pointer is evaluated for each item of an implied DO
steps(1)%p => add_one
steps(2)%p => add_ten
k = [5, (run_function(0, steps(i)%p), i = 1, 2)]
if (any(k /= [5, 1, 10])) error stop 10
do i = 1, 2
    n = 0
    call run_one(n, steps(i)%p)
    if (n /= k(i+1)) error stop 11
end do

! The procedure changes the pointer
one => add_one
call change(one)
n = 0
call one(n)
if (n /= 10) error stop 12
call set(one)
call one(n)
if (n /= 11) error stop 13
call change(steps(1)%p)
call steps(1)%p(n)
if (n /= 21) error stop 14
call change_explicit(unknown)
if (associated(unknown)) error stop 15
if (change_function(steps(1)%p) /= 7) error stop 16
if (.not. associated(steps(1)%p, add_one)) error stop 17

! Optional dummies
call forward_optional(n)
if (n /= 0) error stop 18
call forward_optional(n, one)
if (n /= 2) error stop 19
nullify(one)
call forward_optional(n, one)
if (n /= 1) error stop 22
end program
