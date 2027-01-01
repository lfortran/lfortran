module spec_expr_forward_func_01_mod
    implicit none

    type :: string_t
        character(len=1), allocatable :: chars(:)
    end type string_t

contains

    pure function extract_c(c, start, finish)
        character(*), intent(in) :: c
        integer, intent(in) :: start, finish
        character(len_extract_c(c, start, finish)) :: extract_c
        if (finish >= start) then
            extract_c = c(start:finish)
        else
            extract_c = ""
        end if
    end function extract_c

    pure function extract_c_plus1(c, start, finish) result(res)
        character(*), intent(in) :: c
        integer, intent(in) :: start, finish
        character(len_extract_c(c, start, finish) + 1) :: res
        if (finish >= start) then
            res = c(start:finish) // "!"
        else
            res = "!"
        end if
    end function extract_c_plus1

    pure function extract_s(s, start, finish)
        type(string_t), intent(in) :: s
        integer, intent(in) :: start, finish
        character(len_extract_s(s, start, finish)) :: extract_s
        integer :: i
        do i = 1, len_extract_s(s, start, finish)
            extract_s(i:i) = s%chars(start + i - 1)
        end do
    end function extract_s

    elemental function len_extract_c(c, start, finish)
        character(*), intent(in) :: c
        integer, intent(in) :: start, finish
        integer :: len_extract_c
        len_extract_c = max(0, min(finish, len(c)) - max(start, 1) + 1)
    end function len_extract_c

    pure function len_extract_s(s, start, finish)
        type(string_t), intent(in) :: s
        integer, intent(in) :: start, finish
        integer :: len_extract_s
        if (.not. allocated(s%chars)) then
            len_extract_s = 0
        else
            len_extract_s = max(0, min(finish, size(s%chars)) - max(start, 1) + 1)
        end if
    end function len_extract_s

end module spec_expr_forward_func_01_mod

program spec_expr_forward_func_01
    use spec_expr_forward_func_01_mod
    implicit none

    type(string_t) :: s
    character(len=:), allocatable :: res

    res = extract_c("abcdef", 2, 4)
    if (len(res) /= 3) error stop 1
    if (res /= "bcd") error stop 2

    res = extract_c("abcdef", 5, 2)
    if (len(res) /= 0) error stop 3

    res = extract_c_plus1("abcdef", 2, 4)
    if (len(res) /= 4) error stop 4
    if (res /= "bcd!") error stop 5

    allocate(s%chars(5))
    s%chars = ['h', 'e', 'l', 'l', 'o']
    res = extract_s(s, 2, 4)
    if (len(res) /= 3) error stop 6
    if (res /= "ell") error stop 7

    res = extract_s(s, 4, 2)
    if (len(res) /= 0) error stop 8

    print *, "ok"
end program spec_expr_forward_func_01
