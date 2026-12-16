module string_fixed_len_assign_02_mod
    implicit none
contains
    subroutine check_no_assign(n, expected_len)
        integer, intent(in) :: n, expected_len
        character(len=n) :: w
        if (len(w) /= expected_len) error stop 1
    end subroutine

    subroutine check_with_assign(n, expected_len, expected_val)
        integer, intent(in) :: n, expected_len
        character(len=*), intent(in) :: expected_val
        character(len=n) :: w
        w = "abcdef"
        if (len(w) /= expected_len) error stop 2
        if (w /= expected_val) error stop 3
    end subroutine

    subroutine check_expr_len(n, expected_len, expected_val)
        integer, intent(in) :: n, expected_len
        character(len=*), intent(in) :: expected_val
        character(len=n-2) :: w
        if (len(w) /= expected_len) error stop 4
        w = "ab"
        if (len(w) /= expected_len) error stop 5
        if (w /= expected_val) error stop 6
    end subroutine
end module

program string_fixed_len_assign_02
    ! A runtime negative character length evaluates to length 0 (F2018 7.4.4.1).
    use string_fixed_len_assign_02_mod, only: check_no_assign, check_with_assign, check_expr_len
    implicit none
    call check_no_assign(-3, 0)
    call check_no_assign(0, 0)
    call check_no_assign(4, 4)

    call check_with_assign(-3, 0, "")
    call check_with_assign(0, 0, "")
    call check_with_assign(4, 4, "abcd")

    call check_expr_len(-1, 0, "")
    call check_expr_len(2, 0, "")
    call check_expr_len(6, 4, "ab  ")
    print *, "ok"
end program
