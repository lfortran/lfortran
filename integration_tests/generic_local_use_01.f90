module generic_local_use_01_ma
    implicit none
    type :: ta
        integer :: i = 0
    end type
    interface operator(==)
        module procedure eq_a
    end interface
    interface operator(/=)
        module procedure neq_a
    end interface
    interface make_val
        module procedure make_a
    end interface
contains
    logical function eq_a(x, y)
        type(ta), intent(in) :: x, y
        eq_a = x%i == y%i
    end function
    logical function neq_a(x, y)
        type(ta), intent(in) :: x, y
        neq_a = x%i /= y%i
    end function
    integer function make_a()
        make_a = 10
    end function
end module

module generic_local_use_01_mb
    implicit none
    type :: tb
        integer :: i = 0
    end type
    interface operator(==)
        module procedure eq_b
    end interface
    interface operator(/=)
        module procedure neq_b
    end interface
    interface make_val
        module procedure make_b
    end interface
contains
    logical function eq_b(x, y)
        type(tb), intent(in) :: x, y
        eq_b = x%i == y%i
    end function
    logical function neq_b(x, y)
        type(tb), intent(in) :: x, y
        neq_b = x%i /= y%i
    end function
    integer function make_b(k)
        integer, intent(in) :: k
        make_b = 20 + k
    end function
end module

! Case 1: Host USE + procedure-local USE (operators + named generic + USE ONLY)
module generic_local_use_01_mc
    use generic_local_use_01_ma
    implicit none
contains
    subroutine test_use_merge()
        use generic_local_use_01_mb
        type(ta) :: a1, a2
        type(tb) :: b1, b2
        a1%i = 3; a2%i = 3
        b1%i = 4; b2%i = 5
        if (.not. (a1 == a2)) error stop 1
        if (a1 /= a2) error stop 2
        if (b1 == b2) error stop 3
        if (.not. (b1 /= b2)) error stop 4
        if (make_val() /= 10) error stop 5
        if (make_val(7) /= 27) error stop 6
    end subroutine

    subroutine test_use_only()
        use generic_local_use_01_mb, only: tb, operator(==), make_val
        type(ta) :: a1, a2
        type(tb) :: b1, b2
        a1%i = 1; a2%i = 1
        b1%i = 2; b2%i = 2
        if (.not. (a1 == a2)) error stop 7
        if (.not. (b1 == b2)) error stop 8
        if (make_val() /= 10) error stop 9
        if (make_val(5) /= 25) error stop 10
    end subroutine

    subroutine test_block_use()
        type(ta) :: a1, a2
        a1%i = 8; a2%i = 8
        block
            use generic_local_use_01_mb
            type(tb) :: b1, b2
            b1%i = 9; b2%i = 9
            if (.not. (a1 == a2)) error stop 11
            if (.not. (b1 == b2)) error stop 12
            if (make_val() /= 10) error stop 13
            if (make_val(3) /= 23) error stop 14
        end block
    end subroutine
end module

! Case 2: Host-declared interface blocks + procedure-local USE
module generic_local_use_01_md
    implicit none
    type :: td
        integer :: i = 0
    end type
    interface operator(==)
        module procedure eq_d
    end interface
    interface make_val
        module procedure make_d
    end interface
contains
    logical function eq_d(x, y)
        type(td), intent(in) :: x, y
        eq_d = x%i == y%i
    end function
    integer function make_d()
        make_d = 30
    end function
    subroutine test_host_iface_plus_local_use()
        use generic_local_use_01_mb
        type(td) :: d1, d2
        type(tb) :: b1, b2
        d1%i = 6; d2%i = 6
        b1%i = 7; b2%i = 7
        if (.not. (d1 == d2)) error stop 15
        if (.not. (b1 == b2)) error stop 16
        if (make_val() /= 30) error stop 17
        if (make_val(4) /= 24) error stop 18
    end subroutine
end module

program generic_local_use_01
    use generic_local_use_01_mc, only: test_use_merge, test_use_only, test_block_use
    use generic_local_use_01_md, only: test_host_iface_plus_local_use
    implicit none
    call test_use_merge()
    call test_use_only()
    call test_block_use()
    call test_host_iface_plus_local_use()
    print *, "ok"
end program
