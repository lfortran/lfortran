program string_128
    implicit none
    integer :: k

    ! Literal negative, zero, and positive lengths
    call test_local_scalar(-1, 0)
    call test_local_scalar(-5, 0)
    call test_local_scalar(0, 0)
    call test_local_scalar(4, 4)

    ! Runtime variable length
    k = -3
    call test_local_scalar(k, 0)
    k = 6
    call test_local_scalar(k, 6)

    ! Expression length (n - 5)
    call test_local_expr(2, 0)
    call test_local_expr(5, 0)
    call test_local_expr(8, 3)

    ! Local automatic character arrays (fixed and dynamic shape)
    call test_local_array(-2, 3, 0, 3)
    call test_local_array(-2, -1, 0, 0)
    call test_local_array(4, 3, 4, 3)

    ! Block construct local automatic character
    k = -4
    block
        character(len=k) :: bc
        if (len(bc) /= 0) error stop 10
        bc = "ignored"
        if (bc /= "") error stop 11
    end block

    k = 3
    block
        character(len=k) :: bc
        if (len(bc) /= 3) error stop 12
        bc = "abc"
        if (bc /= "abc") error stop 13
    end block

    ! Explicit-length character dummy argument with negative length
    call test_dummy(-2, "")
    call test_dummy(3, "xyz")

    print *, "ok"

contains

    subroutine test_local_scalar(n, expected)
        integer, intent(in) :: n, expected
        character(len=n) :: c
        if (len(c) /= expected) error stop 1
        c = "abcd"
        if (expected == 0) then
            if (c /= "") error stop 2
        else if (expected == 4) then
            if (c /= "abcd") error stop 3
        end if
    end subroutine

    subroutine test_local_expr(n, expected)
        integer, intent(in) :: n, expected
        character(len=n - 5) :: c
        if (len(c) /= expected) error stop 4
    end subroutine

    subroutine test_local_array(n, m, exp_len, exp_size)
        integer, intent(in) :: n, m, exp_len, exp_size
        character(len=n) :: a(3)
        character(len=n) :: b(m)
        if (len(a) /= exp_len) error stop 5
        if (size(a) /= 3) error stop 6
        if (len(b) /= exp_len) error stop 7
        if (size(b) /= exp_size) error stop 8
    end subroutine

    subroutine test_dummy(n, c)
        integer, intent(in) :: n
        character(len=n), intent(in) :: c
        if (n < 0) then
            if (len(c) /= 0) error stop 9
        else
            if (len(c) /= n) error stop 9
        end if
    end subroutine

end program
