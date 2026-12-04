program string_stack_fixed_01
    implicit none
    integer :: i, acc

    call test_assignment_and_padding()
    call test_overlapping_slices()
    call test_boundary_lengths()

    acc = 0
    do i = 1, 1000
        call hot_sub_with_unused_local_string(i, acc)
    end do
    if (acc /= 500500) error stop 10
    print *, "ok"
contains

    subroutine test_assignment_and_padding()
        character(len=8) :: s
        character(len=12) :: long_s
        character(len=3) :: short_s

        ! Exact length
        s = "abcdefgh"
        if (s /= "abcdefgh") error stop 1

        ! Truncation (RHS longer than LHS)
        long_s = "0123456789AB"
        s = long_s
        if (s /= "01234567") error stop 2

        ! Blank-padding (RHS shorter than LHS)
        short_s = "xyz"
        s = short_s
        if (s /= "xyz     ") error stop 3
        if (len_trim(s) /= 3) error stop 4

        ! Empty RHS
        s = ""
        if (s /= "        ") error stop 5
        if (len_trim(s) /= 0) error stop 6
    end subroutine

    subroutine test_overlapping_slices()
        character(len=8) :: s

        ! Overlapping left-shift self-slice copy
        s = "abcdefgh"
        s = s(2:5)
        if (s /= "bcde    ") error stop 7

        ! Overlapping right-shift slice copy
        s = "abcdefgh"
        s(3:6) = s(1:4)
        if (s /= "ababcdgh") error stop 8

        ! Self-assignment
        s = s
        if (s /= "ababcdgh") error stop 9
    end subroutine

    subroutine test_boundary_lengths()
        character(len=4096) :: at_limit
        character(len=4097) :: over_limit

        at_limit = "hello"
        over_limit = "world"
        if (at_limit(1:5) /= "hello") error stop 11
        if (at_limit(4096:4096) /= " ") error stop 12
        if (over_limit(1:5) /= "world") error stop 13
        if (over_limit(4097:4097) /= " ") error stop 14
    end subroutine

    subroutine hot_sub_with_unused_local_string(k, total)
        integer, intent(in) :: k
        integer, intent(inout) :: total
        character(len=64) :: err_msg

        if (k < 0) then
            err_msg = "negative input"
            print *, err_msg
            error stop 15
        end if
        total = total + k
    end subroutine

end program string_stack_fixed_01
