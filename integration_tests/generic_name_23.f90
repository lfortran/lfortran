! A procedure is use associated with the name of a generic interface that was
! use associated before and does not include it. The generic interface of a
! third module includes it: the name then is that of one generic interface
! with all of the specific procedures.

module generic_name_23_users
    ! The merged generic interface is also use associated from here.
    use generic_name_23_flag
    use generic_name_23_square, only: area, reset
    use generic_name_23_both
    implicit none
    interface
        module integer function in_submodule()
        end function
    end interface
contains
    integer function in_module()
        in_module = area(3) + 100*area(2.0) + 1000*area(.true.)
    end function

    subroutine only_everywhere()
        use generic_name_23_flag, only: area, reset
        use generic_name_23_square, only: area, reset
        use generic_name_23_both, only: area, reset
        integer :: i
        real :: x
        logical :: l
        i = 1
        x = 1
        l = .true.
        call reset(i)
        call reset(x)
        call reset(l)
        if (i /= 0) error stop
        if (x /= 0) error stop
        if (l) error stop
        if (area(4) /= 16) error stop
        if (area(.true.) /= 1) error stop
        if (area(3.0) /= 9) error stop
    end subroutine

    subroutine renamed()
        ! `square` has the name `area` here, and `sq` in the third module.
        use generic_name_23_flag, only: area
        use generic_name_23_square, only: area => square
        use generic_name_23_renamed, only: area
        if (area(2) /= 40) error stop
        if (area("abc") /= 3) error stop
        if (area(.true.) /= 1) error stop
    end subroutine

    subroutine local_name()
        ! The generic interfaces are the ones that are renamed.
        use generic_name_23_flag, only: size_of => area
        use generic_name_23_square, only: size_of => area
        use generic_name_23_both, only: size_of => area
        if (size_of(5) /= 25) error stop
        if (size_of(1.0) /= 1) error stop
        if (size_of(.false.) /= 0) error stop
    end subroutine

    subroutine two_statements()
        ! Two USE statements of one module.
        use generic_name_23_flag, only: area
        use generic_name_23_square, only: area
        use generic_name_23_square, only: another => area, area
        use generic_name_23_both, only: area
        if (area(5) /= 25) error stop
        if (another(6) /= 36) error stop
        if (area(2.0) /= 4) error stop
        if (area(.true.) /= 1) error stop
    end subroutine

    subroutine unused_name()
        ! `area` is ambiguous here, which is valid: it is not used.
        use generic_name_23_flag, only: area
        use generic_name_23_square, only: area, square
        if (square(1) /= 10) error stop
    end subroutine
end module

submodule (generic_name_23_users) generic_name_23_sub
    use generic_name_23_flag, only: measure => area
    use generic_name_23_square, only: measure => area
    use generic_name_23_both, only: measure => area
    implicit none
contains
    module procedure in_submodule
        in_submodule = measure(3) + 100*measure(2.0) + 1000*measure(.true.)
    end procedure
end submodule

program generic_name_23
    use generic_name_23_users
    implicit none
    if (in_module() /= 1409) error stop
    if (in_submodule() /= 1409) error stop
    if (area(6) /= 36) error stop
    if (area(2.0) /= 4) error stop
    if (area(.true.) /= 1) error stop
    call only_everywhere()
    call renamed()
    call local_name()
    call two_statements()
    call unused_name()
    print *, "ok"
end program
