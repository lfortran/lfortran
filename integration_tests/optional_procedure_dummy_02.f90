! An absent optional procedure stays absent when it is passed on to a dummy
! whose interface is declared in another way.
module optional_procedure_dummy_02_mod
    use iso_c_binding, only: c_int
    implicit none
    abstract interface
        integer function scale_rule(amount)
            integer, intent(in) :: amount
        end function
        subroutine notify_rule(amount)
            integer, intent(inout) :: amount
        end subroutine
        integer(c_int) function c_rule(amount) bind(C)
            import :: c_int
            integer(c_int), intent(in) :: amount
        end function
    end interface

    type :: rule_box
        procedure(scale_rule), pointer, nopass :: rule => null()
    end type
contains
    ! The interface of the dummy gets more precise.
    integer function outer_typed(rule)
        integer, external, optional :: rule
        outer_typed = inner_explicit(rule)
    end function

    integer function outer_proc(rule)
        procedure(integer), optional :: rule
        outer_proc = inner_explicit(rule)
    end function

    ! The interface of the dummy gets less precise.
    integer function outer_explicit(rule)
        procedure(scale_rule), optional :: rule
        outer_explicit = 100 * inner_typed(rule) + inner_proc(rule)
    end function

    integer function inner_explicit(rule)
        procedure(scale_rule), optional :: rule
        inner_explicit = -1
        if (present(rule)) inner_explicit = rule(4)
    end function

    integer function inner_typed(rule)
        integer, external, optional :: rule
        inner_typed = 7
        if (present(rule)) inner_typed = rule(5)
    end function

    integer function inner_proc(rule)
        procedure(integer), optional :: rule
        inner_proc = 8
        if (present(rule)) inner_proc = rule(6)
    end function

    subroutine outer_sub(notify, amount)
        procedure(notify_rule), optional :: notify
        integer, intent(inout) :: amount
        call inner_sub(notify, amount)
    end subroutine

    subroutine inner_sub(notify, amount)
        external :: notify
        optional :: notify
        integer, intent(inout) :: amount
        if (present(notify)) then
            call notify(amount)
        else
            amount = -amount
        end if
    end subroutine

    ! A pointer that is not associated is an absent argument.
    integer function from_pointer(associate_it, rule)
        logical, intent(in) :: associate_it
        integer, external :: rule
        procedure(scale_rule), pointer :: p
        p => null()
        if (associate_it) p => rule
        from_pointer = inner_typed(p)
    end function

    integer function from_component(box)
        type(rule_box), intent(in) :: box
        from_component = inner_typed(box%rule)
    end function

    ! The absent argument is passed on several times.
    recursive integer function chain_typed(n, rule) result(r)
        integer, intent(in) :: n
        integer, external, optional :: rule
        r = 0
        if (present(rule)) r = rule(n)
        if (n > 0) r = r + chain_explicit(n - 1, rule)
    end function

    recursive integer function chain_explicit(n, rule) result(r)
        integer, intent(in) :: n
        procedure(scale_rule), optional :: rule
        r = 0
        if (present(rule)) r = rule(n)
        if (n > 0) r = r + chain_typed(n - 1, rule)
    end function

    integer(c_int) function inner_c(rule) bind(C)
        procedure(c_rule), optional :: rule
        inner_c = 9
        if (present(rule)) inner_c = rule(8_c_int)
    end function

    integer function outer_c(rule)
        integer(c_int), external, optional :: rule
        outer_c = inner_c(rule)
    end function
end module

program optional_procedure_dummy_02
    use optional_procedure_dummy_02_mod
    implicit none
    integer, external :: triple
    external :: add_nine
    procedure(c_rule) :: halve
    type(rule_box) :: box
    integer :: amount

    if (outer_typed() /= -1) error stop 1
    if (outer_typed(triple) /= 12) error stop 2
    if (outer_proc() /= -1) error stop 3
    if (outer_proc(triple) /= 12) error stop 4
    if (outer_explicit() /= 708) error stop 5
    if (outer_explicit(triple) /= 1518) error stop 6
    amount = 2
    call outer_sub(amount=amount)
    if (amount /= -2) error stop 7
    call outer_sub(add_nine, amount)
    if (amount /= 7) error stop 8
    if (from_pointer(.false., triple) /= 7) error stop 9
    if (from_pointer(.true., triple) /= 15) error stop 10
    if (from_component(box) /= 7) error stop 11
    box%rule => triple
    if (from_component(box) /= 15) error stop 12
    if (chain_typed(3) /= 0) error stop 13
    if (chain_typed(3, triple) /= 18) error stop 14
    if (outer_c() /= 9) error stop 15
    if (outer_c(halve) /= 4) error stop 16
end program

integer function triple(amount)
    implicit none
    integer, intent(in) :: amount
    triple = 3 * amount
end function

subroutine add_nine(amount)
    implicit none
    integer, intent(inout) :: amount
    amount = amount + 9
end subroutine

integer(c_int) function halve(amount) bind(C)
    use iso_c_binding, only: c_int
    implicit none
    integer(c_int), intent(in) :: amount
    halve = amount / 2_c_int
end function
