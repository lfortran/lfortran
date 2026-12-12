! A generic reference that matches no specific of a generic brought by a
! local USE is resolved with the host's generic of the same name
! (F2023 15.5.5.2p4), for calls and function references, with `only:`, in
! a BLOCK and in internal procedures. A matching local specific still wins.
module generic_name_15_ints
    implicit none
    interface move
        module procedure move_int
    end interface
    interface get
        module procedure get_int
    end interface
contains
    subroutine move_int(a, b)
        integer, intent(inout) :: a, b
        b = a
        a = 0
    end subroutine

    integer function get_int(a)
        integer, intent(in) :: a
        get_int = a + 1
    end function
end module

module generic_name_15_base
    implicit none
    type :: base_t
        integer :: k = 0
    end type
    interface move
        module procedure move_base, move_int_host
    end interface
    interface get
        module procedure get_base, get_int_host
    end interface
contains
    subroutine move_base(a, b)
        type(base_t), intent(inout) :: a, b
        b%k = a%k
        a%k = 0
    end subroutine

    subroutine move_int_host(a, b)
        integer, intent(inout) :: a, b
        b = a + 100
        a = -1
    end subroutine

    integer function get_base(a)
        type(base_t), intent(in) :: a
        get_base = a%k + 10
    end function

    integer function get_int_host(a)
        integer, intent(in) :: a
        get_int_host = a + 1000
    end function
end module

module generic_name_15_user
    use generic_name_15_base
    implicit none
contains
    subroutine transfer(a, b)
        use generic_name_15_ints
        type(base_t), intent(inout) :: a, b
        integer :: i, j
        call move(a, b)
        i = 5
        j = 0
        call move(i, j)
        if (i /= 0 .or. j /= 5) error stop
    end subroutine

    subroutine transfer_only(a, b)
        use generic_name_15_ints, only: move
        type(base_t), intent(inout) :: a, b
        call move(a, b)
    end subroutine

    subroutine transfer_block(a, b)
        type(base_t), intent(inout) :: a, b
        integer :: i, j
        block
            use generic_name_15_ints
            call move(a, b)
            i = 6
            j = 0
            call move(i, j)
        end block
        if (i /= 0 .or. j /= 6) error stop
    end subroutine

    subroutine transfer_internal(a, b)
        use generic_name_15_ints
        type(base_t), intent(inout) :: a, b
        call inner()
    contains
        subroutine inner()
            call move(a, b)
        end subroutine
    end subroutine

    integer function fetch(a)
        use generic_name_15_ints
        type(base_t), intent(in) :: a
        fetch = get(a) + 100*get(3)
    end function

    integer function fetch_keyword(a)
        use generic_name_15_ints
        type(base_t), intent(in) :: a
        fetch_keyword = get(a=a) + 100*get(a=4)
    end function
end module

program generic_name_15
    use generic_name_15_user
    implicit none
    type(base_t) :: x, y

    x%k = 7
    call transfer(x, y)
    if (y%k /= 7 .or. x%k /= 0) error stop

    x%k = 8
    y%k = 0
    call transfer_only(x, y)
    if (y%k /= 8 .or. x%k /= 0) error stop

    x%k = 9
    y%k = 0
    call transfer_block(x, y)
    if (y%k /= 9 .or. x%k /= 0) error stop

    x%k = 11
    y%k = 0
    call transfer_internal(x, y)
    if (y%k /= 11 .or. x%k /= 0) error stop

    x%k = 12
    y%k = 0
    call transfer_main(x, y)
    if (y%k /= 12 .or. x%k /= 0) error stop

    x%k = 5
    if (fetch(x) /= 415) error stop
    if (fetch_keyword(x) /= 515) error stop
    print *, "ok"
contains
    subroutine transfer_main(a, b)
        use generic_name_15_ints
        type(base_t), intent(inout) :: a, b
        call move(a, b)
    end subroutine
end program
