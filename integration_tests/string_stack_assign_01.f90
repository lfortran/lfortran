program string_stack_assign_01
    implicit none

    call test_fixed_assignments()
    call test_loop_reassignment()
    call test_dynamic_rhs("hi")
    call test_dynamic_rhs("")
    call test_dynamic_rhs("0123456789abcdef")
    call test_dynamic_rhs("exactly8")
    print *, "ok"
contains

    subroutine test_fixed_assignments()
        character(len=8) :: dst
        character(len=3) :: short_src
        character(len=8) :: exact_src
        character(len=14) :: long_src

        ! Empty string assignment -> all spaces
        dst = ""
        if (dst /= "        ") error stop 1
        if (len_trim(dst) /= 0) error stop 2

        ! Shorter string with space padding
        short_src = "abc"
        dst = short_src
        if (dst /= "abc     ") error stop 3
        if (len_trim(dst) /= 3) error stop 4

        ! Exact-length string
        exact_src = "12345678"
        dst = exact_src
        if (dst /= "12345678") error stop 5
        if (len_trim(dst) /= 8) error stop 6

        ! Longer string truncated to target length
        long_src = "ABCDEFGHIJKLMN"
        dst = long_src
        if (dst /= "ABCDEFGH") error stop 7
        if (len_trim(dst) /= 8) error stop 8

        ! Reassign back to shorter string to verify trailing padding overwrites old bytes
        dst = "Z"
        if (dst /= "Z       ") error stop 9
        if (len_trim(dst) /= 1) error stop 10

        ! Reassign back to empty string
        dst = ""
        if (dst /= "        ") error stop 11
    end subroutine

    subroutine test_loop_reassignment()
        character(len=10) :: buf
        character(len=16) :: src
        integer :: i, m

        src = "0123456789abcdef"
        buf = "initial!!!"

        do i = 0, 25
            m = mod(i, 16)
            if (m == 0) then
                buf = ""
                if (buf /= "          ") error stop 20
            else
                buf = src(1:m)
                if (m < 10) then
                    if (buf(1:m) /= src(1:m)) error stop 21
                    if (buf(m+1:10) /= repeat(" ", 10 - m)) error stop 22
                    if (len_trim(buf) /= m) error stop 23
                else
                    if (buf /= src(1:10)) error stop 24
                    if (len_trim(buf) /= 10) error stop 25
                end if
            end if
        end do
    end subroutine

    subroutine test_dynamic_rhs(src)
        character(len=*), intent(in) :: src
        character(len=8) :: dst
        integer :: n

        dst = "xxxxxxxx"
        dst = src
        n = min(len(src), 8)
        if (n > 0) then
            if (dst(1:n) /= src(1:n)) error stop 30
        end if
        if (n < 8) then
            if (dst(n+1:8) /= repeat(" ", 8 - n)) error stop 31
        end if
    end subroutine

end program string_stack_assign_01
