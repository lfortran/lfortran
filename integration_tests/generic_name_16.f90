! An operation that matches no specific of a defined operator brought by a
! local USE is resolved with the host's operator of the same name
! (F2023 15.5.5.2p4), for defined unary and binary operators and for
! extended intrinsic operators, in a procedure, a BLOCK and an internal
! procedure. The local specifics are still used for the operands they match.
module generic_name_16_ints
    implicit none
    type :: int_t
        integer :: v = 0
    end type
    interface operator(.mv.)
        module procedure mv_int
    end interface
    interface operator(.neg.)
        module procedure neg_int
    end interface
    interface operator(+)
        module procedure add_int
    end interface
    interface operator(==)
        module procedure eq_int
    end interface
    interface operator(>)
        module procedure gt_int
    end interface
    interface operator(.and.)
        module procedure and_int
    end interface
contains
    integer function mv_int(a, b)
        type(int_t), intent(in) :: a, b
        mv_int = a%v - b%v
    end function

    integer function neg_int(a)
        type(int_t), intent(in) :: a
        neg_int = -a%v
    end function

    integer function add_int(a, b)
        type(int_t), intent(in) :: a, b
        add_int = a%v + b%v
    end function

    logical function eq_int(a, b)
        type(int_t), intent(in) :: a, b
        eq_int = a%v == b%v
    end function

    logical function gt_int(a, b)
        type(int_t), intent(in) :: a, b
        gt_int = a%v > b%v
    end function

    logical function and_int(a, b)
        type(int_t), intent(in) :: a, b
        and_int = a%v /= 0 .and. b%v /= 0
    end function
end module

module generic_name_16_base
    implicit none
    type :: base_t
        integer :: k = 0
    end type
    interface operator(.mv.)
        module procedure mv_base
    end interface
    interface operator(.neg.)
        module procedure neg_base
    end interface
    interface operator(+)
        module procedure add_base
    end interface
    interface operator(==)
        module procedure eq_base
    end interface
    interface operator(>)
        module procedure gt_base
    end interface
    interface operator(.and.)
        module procedure and_base
    end interface
contains
    integer function mv_base(a, b)
        type(base_t), intent(in) :: a, b
        mv_base = 10*a%k + b%k
    end function

    integer function neg_base(a)
        type(base_t), intent(in) :: a
        neg_base = 100 - a%k
    end function

    integer function add_base(a, b)
        type(base_t), intent(in) :: a, b
        add_base = 1000*a%k + b%k
    end function

    logical function eq_base(a, b)
        type(base_t), intent(in) :: a, b
        eq_base = mod(a%k, 2) == mod(b%k, 2)
    end function

    logical function gt_base(a, b)
        type(base_t), intent(in) :: a, b
        gt_base = a%k < b%k
    end function

    logical function and_base(a, b)
        type(base_t), intent(in) :: a, b
        and_base = a%k > 5 .and. b%k > 5
    end function
end module

module generic_name_16_user
    use generic_name_16_base
    implicit none
contains
    subroutine check(a, b)
        use generic_name_16_ints
        type(base_t), intent(in) :: a, b
        type(int_t) :: i, j
        if ((a .mv. b) /= 73) error stop
        if (.neg. a /= 93) error stop
        if (a + b /= 7003) error stop
        if (.not. (a == b)) error stop
        if (a > b) error stop
        if (.not. (b > a)) error stop
        if (a .and. b) error stop
        i%v = 7
        j%v = 3
        if ((i .mv. j) /= 4) error stop
        if (.neg. i /= -7) error stop
        if (i + j /= 10) error stop
        if (i == j) error stop
        if (.not. (i > j)) error stop
        if (.not. (i .and. j)) error stop
    end subroutine

    subroutine check_block(a, b)
        type(base_t), intent(in) :: a, b
        block
            use generic_name_16_ints
            if ((a .mv. b) /= 73) error stop
            if (.neg. a /= 93) error stop
            if (a + b /= 7003) error stop
            if (.not. (a == b)) error stop
            if (.not. (b > a)) error stop
        end block
    end subroutine

    subroutine check_internal(a, b)
        use generic_name_16_ints
        type(base_t), intent(in) :: a, b
        call inner()
    contains
        subroutine inner()
            if ((a .mv. b) /= 73) error stop
            if (.neg. a /= 93) error stop
            if (a + b /= 7003) error stop
            if (.not. (a == b)) error stop
            if (.not. (b > a)) error stop
        end subroutine
    end subroutine
end module

program generic_name_16
    use generic_name_16_user
    implicit none
    type(base_t) :: x, y
    x%k = 7
    y%k = 3
    call check(x, y)
    call check_block(x, y)
    call check_internal(x, y)
    print *, "ok"
end program
