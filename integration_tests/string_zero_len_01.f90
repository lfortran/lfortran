program string_zero_len_01
    implicit none
    integer :: r

    call test_zero_len_local()
    call test_optional_string_arg()
    call test_deferred_allocatable_string()

    r = count_matches("alpha", "alpha", 100)
    if (r /= 100) error stop 20
    r = count_matches("alpha", "beta", 100)
    if (r /= 0) error stop 21

    print *, "ok"
contains

    subroutine test_zero_len_local()
        character(len=0) :: empty1, empty2
        character(len=4) :: non_empty

        if (len(empty1) /= 0) error stop 1
        if (len_trim(empty1) /= 0) error stop 2
        if (empty1 /= "") error stop 3
        if (empty1 /= "   ") error stop 4
        if (empty1 /= empty2) error stop 5

        empty1 = "abc"
        if (len(empty1) /= 0) error stop 6
        if (empty1 /= "") error stop 7

        non_empty = empty1
        if (non_empty /= "    ") error stop 8
    end subroutine

    subroutine opt_helper(opt_s, out_len)
        character(len=*), intent(in), optional :: opt_s
        integer, intent(out) :: out_len
        if (present(opt_s)) then
            out_len = len(opt_s)
        else
            out_len = -1
        end if
    end subroutine

    subroutine test_optional_string_arg()
        integer :: l, i

        do i = 1, 100
            call opt_helper(out_len=l)
            if (l /= -1) error stop 10
        end do

        call opt_helper("hello", l)
        if (l /= 5) error stop 11

        call opt_helper("", l)
        if (l /= 0) error stop 12
    end subroutine

    subroutine test_deferred_allocatable_string()
        character(len=:), allocatable :: s

        if (allocated(s)) error stop 15
        s = ""
        if (.not. allocated(s)) error stop 16
        if (len(s) /= 0) error stop 17
        if (s /= "") error stop 18

        s = "fortran"
        if (len(s) /= 7) error stop 19
        if (s /= "fortran") error stop 22

        deallocate(s)
        if (allocated(s)) error stop 23
    end subroutine

    integer function count_matches(a, b, n) result(cnt)
        character(len=*), intent(in) :: a, b
        integer, intent(in) :: n
        integer :: i

        cnt = 0
        do i = 1, n
            if (a == b) then
                cnt = cnt + 1
            end if
        end do
    end function

end program string_zero_len_01
