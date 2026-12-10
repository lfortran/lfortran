! An assignment that matches no specific of a defined assignment brought by
! a local USE is resolved with the host's defined assignment
! (F2023 15.5.5.2p4), in a procedure, a BLOCK and an internal procedure,
! instead of falling back to intrinsic assignment. The local specific is
! still used for the operands it matches.
module generic_name_17_ints
    implicit none
    interface assignment(=)
        module procedure assign_int
    end interface
contains
    subroutine assign_int(b, a)
        integer, intent(out) :: b
        logical, intent(in) :: a
        b = merge(1, 0, a)
    end subroutine
end module

module generic_name_17_base
    implicit none
    type :: base_t
        integer :: k = 0
    end type
    interface assignment(=)
        module procedure assign_base
    end interface
contains
    elemental subroutine assign_base(b, a)
        type(base_t), intent(out) :: b
        type(base_t), intent(in) :: a
        b%k = 10*a%k
    end subroutine
end module

module generic_name_17_user
    use generic_name_17_base
    implicit none
contains
    subroutine transfer(a, b)
        use generic_name_17_ints
        type(base_t), intent(inout) :: a, b
        integer :: i
        b = a
        a%k = 0
        i = .true.
        if (i /= 1) error stop
    end subroutine

    subroutine transfer_array(a, b)
        use generic_name_17_ints
        type(base_t), intent(in) :: a(:)
        type(base_t), intent(inout) :: b(:)
        b = a
    end subroutine

    subroutine transfer_block(a, b)
        type(base_t), intent(inout) :: a, b
        integer :: i
        block
            use generic_name_17_ints
            b = a
            a%k = 0
            i = .false.
        end block
        if (i /= 0) error stop
    end subroutine

    subroutine transfer_internal(a, b)
        use generic_name_17_ints
        type(base_t), intent(inout) :: a, b
        call inner()
    contains
        subroutine inner()
            b = a
            a%k = 0
        end subroutine
    end subroutine
end module

program generic_name_17
    use generic_name_17_user
    implicit none
    type(base_t) :: x, y, xs(2), ys(2)

    x%k = 7
    call transfer(x, y)
    if (y%k /= 70 .or. x%k /= 0) error stop

    xs%k = [1, 2]
    call transfer_array(xs, ys)
    if (any(ys%k /= [10, 20])) error stop

    x%k = 8
    y%k = 0
    call transfer_block(x, y)
    if (y%k /= 80 .or. x%k /= 0) error stop

    x%k = 9
    y%k = 0
    call transfer_internal(x, y)
    if (y%k /= 90 .or. x%k /= 0) error stop
    print *, "ok"
end program
