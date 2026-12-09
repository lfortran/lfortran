module generic_name_14_mod
    implicit none

    interface g
        module procedure g_scalar, g_array
    end interface

    interface s
        module procedure s_scalar, s_array
    end interface

contains

    elemental integer function g_scalar(n, flag)
        integer, intent(in) :: n
        logical, intent(in), optional :: flag
        g_scalar = 1
        if (present(flag)) then
            if (flag) g_scalar = 11
        end if
    end function

    integer function g_array(n, sep, flag)
        integer, intent(in) :: n(:)
        character(*), intent(in), optional :: sep
        logical, intent(in), optional :: flag
        g_array = 2
        if (present(sep)) g_array = g_array + 100
        if (present(flag)) then
            if (flag) g_array = g_array + 20
        end if
    end function

    elemental subroutine s_scalar(n, out, flag)
        integer, intent(in) :: n
        integer, intent(out) :: out
        logical, intent(in), optional :: flag
        out = 10
        if (present(flag)) then
            if (flag) out = 11
        end if
    end subroutine

    subroutine s_array(n, out, sep, flag)
        integer, intent(in) :: n(:)
        integer, intent(out) :: out(:)
        character(*), intent(in), optional :: sep
        logical, intent(in), optional :: flag
        out = 20
        if (present(sep)) out = out + 100
        if (present(flag)) then
            if (flag) out = out + 2
        end if
    end subroutine

end module

program generic_name_14
    use generic_name_14_mod
    implicit none

    integer :: res, s_out
    integer :: a_out(2)

    ! Module generic function: nonelemental specific must win over elemental
    ! even when an optional dummy before the keyword argument is omitted.
    if (size([g(n=[1, 2])]) /= 1) error stop 1
    if (g(n=[1, 2]) /= 2) error stop 2

    if (size([g([1, 2], flag=.true.)]) /= 1) error stop 3
    if (g([1, 2], flag=.true.) /= 22) error stop 4

    if (size([g(n=[1, 2], flag=.true.)]) /= 1) error stop 5
    if (g(n=[1, 2], flag=.true.) /= 22) error stop 6

    if (size([g(n=[1, 2], sep=",", flag=.true.)]) /= 1) error stop 7
    if (g(n=[1, 2], sep=",", flag=.true.) /= 122) error stop 8

    ! Scalar actual falls back to elemental specific.
    res = g(1, flag=.true.)
    if (res /= 11) error stop 9
    res = g(n=1, flag=.false.)
    if (res /= 1) error stop 10

    ! Module generic subroutine: nonelemental specific must win over elemental.
    call s([1, 2], a_out, flag=.true.)
    if (any(a_out /= [22, 22])) error stop 11

    call s(n=[1, 2], out=a_out, flag=.true.)
    if (any(a_out /= [22, 22])) error stop 12

    call s(n=[1, 2], out=a_out, sep=",", flag=.true.)
    if (any(a_out /= [122, 122])) error stop 13

    ! Scalar actual falls back to elemental subroutine.
    call s(1, s_out, flag=.true.)
    if (s_out /= 11) error stop 14

    print *, "ok"
end program
