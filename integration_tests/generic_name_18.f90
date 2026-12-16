! A unary `+`, `-`, `.not.` or a `//` that matches no specific of the
! operator brought by a local USE is resolved with the host's operator of
! the same name (F2023 15.5.5.2p4), in a procedure, a BLOCK and an internal
! procedure. The operand type is declared in a module other than the
! operators. The local specifics are still used for the operands they match.
module generic_name_18_t
    implicit none
    type :: t
        integer :: k = 0
    end type
end module

module generic_name_18_ops
    use generic_name_18_t
    implicit none
    interface operator(+)
        module procedure pos_t
    end interface
    interface operator(-)
        module procedure neg_t
    end interface
    interface operator(.not.)
        module procedure not_t
    end interface
    interface operator(//)
        module procedure cat_t
    end interface
contains
    integer function pos_t(a)
        type(t), intent(in) :: a
        pos_t = a%k + 40
    end function

    integer function neg_t(a)
        type(t), intent(in) :: a
        neg_t = -10*a%k
    end function

    integer function not_t(a)
        type(t), intent(in) :: a
        not_t = a%k + 500
    end function

    integer function cat_t(a, b)
        type(t), intent(in) :: a, b
        cat_t = 1000*a%k + b%k
    end function
end module

module generic_name_18_ints
    implicit none
    type :: u
        integer :: j = 0
    end type
    interface operator(+)
        module procedure pos_u
    end interface
    interface operator(-)
        module procedure neg_u
    end interface
    interface operator(.not.)
        module procedure not_i
    end interface
    interface operator(//)
        module procedure cat_i
    end interface
contains
    integer function pos_u(a)
        type(u), intent(in) :: a
        pos_u = a%j + 1
    end function

    integer function neg_u(a)
        type(u), intent(in) :: a
        neg_u = 7 - a%j
    end function

    integer function not_i(a)
        integer, intent(in) :: a
        not_i = -a
    end function

    integer function cat_i(a, b)
        integer, intent(in) :: a, b
        cat_i = 10*a + b
    end function
end module

module generic_name_18_user
    use generic_name_18_t
    use generic_name_18_ops
    implicit none
contains
    subroutine check(a, b)
        use generic_name_18_ints
        type(t), intent(in) :: a, b
        type(u) :: c
        c%j = 5
        if (+a /= 42) error stop
        if (-a /= -20) error stop
        if ((.not. a) /= 502) error stop
        if (a // b /= 2003) error stop
        if (+c /= 6) error stop
        if (-c /= 2) error stop
        if ((.not. 4) /= -4) error stop
        if (1 // 2 /= 12) error stop
    end subroutine

    subroutine check_block(a, b)
        type(t), intent(in) :: a, b
        block
            use generic_name_18_ints
            if (+a /= 42) error stop
            if (-a /= -20) error stop
            if ((.not. a) /= 502) error stop
            if (a // b /= 2003) error stop
            if ((.not. 4) /= -4) error stop
        end block
    end subroutine

    subroutine check_internal(a, b)
        use generic_name_18_ints
        type(t), intent(in) :: a, b
        call inner()
    contains
        subroutine inner()
            if (+a /= 42) error stop
            if (-a /= -20) error stop
            if ((.not. a) /= 502) error stop
            if (a // b /= 2003) error stop
            if (1 // 2 /= 12) error stop
        end subroutine
    end subroutine
end module

program generic_name_18
    use generic_name_18_user
    implicit none
    type(t) :: x, y
    x%k = 2
    y%k = 3
    call check(x, y)
    call check_block(x, y)
    call check_internal(x, y)
    print *, "ok"
end program
