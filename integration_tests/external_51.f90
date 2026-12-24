! A name that the host declares as an external procedure is hidden in a nested
! scoping unit that declares the same name.
module external_51_mod
    implicit none
    integer, external :: rate
contains
    integer function host_rate(k)
        integer, intent(in) :: k
        host_rate = rate(k)
    end function

    ! Without a dimension, a reference with an argument list is a function
    ! reference: this is the external function again.
    integer function typed_again(k)
        integer, intent(in) :: k
        integer :: rate
        typed_again = rate(k)
    end function

    integer function local_array(k)
        integer, intent(in) :: k
        integer :: rate(3)
        rate = [4, 5, 6]
        local_array = rate(k)
    end function

    integer function local_scalar()
        integer :: rate
        rate = 8
        local_scalar = 2 * rate
    end function

    integer function dummy_array(rate)
        integer, intent(in) :: rate(:)
        dummy_array = sum(rate)
    end function

    integer function dummy_procedure(rate, k)
        procedure(integer) :: rate
        integer, intent(in) :: k
        dummy_procedure = rate(k)
    end function

    integer function in_block(k)
        integer, intent(in) :: k
        in_block = rate(k)
        block
            integer :: rate
            rate = 9
            in_block = in_block + rate
        end block
        in_block = in_block + rate(k)
    end function
end module

subroutine outer(rule, y)
    implicit none
    integer, external :: rule
    integer, intent(out) :: y
    interface
        subroutine inner(rule, y)
            implicit none
            procedure(integer) :: rule
            integer, intent(out) :: y
        end subroutine
    end interface
    call inner(rule, y)
    y = y + rule(1)
end subroutine

subroutine inner(rule, y)
    implicit none
    procedure(integer) :: rule
    integer, intent(out) :: y
    y = rule(3)
end subroutine

integer function rate(k)
    implicit none
    integer, intent(in) :: k
    rate = 10 * k
end function

integer function triple(k)
    implicit none
    integer, intent(in) :: k
    triple = 3 * k
end function

program external_51
    use external_51_mod, only: host_rate, typed_again, local_array, &
        local_scalar, dummy_array, dummy_procedure, in_block
    implicit none
    integer, external :: triple
    integer :: y

    if (host_rate(2) /= 20) error stop 1
    if (typed_again(3) /= 30) error stop 2
    if (local_array(3) /= 6) error stop 3
    if (local_scalar() /= 16) error stop 4
    if (dummy_array([1, 2, 4]) /= 7) error stop 5
    if (dummy_procedure(triple, 5) /= 15) error stop 6
    if (in_block(1) /= 29) error stop 7
    call outer(triple, y)
    if (y /= 12) error stop 8
    call contained(y)
    if (y /= 6) error stop 9
    if (triple(3) /= 9) error stop 10
contains
    subroutine contained(y)
        integer, intent(out) :: y
        integer :: triple
        triple = 6
        y = triple
    end subroutine
end program
