module char_call_in_dummy_decl_01_mod
    implicit none

    abstract interface
        function abs_adjustl_fn(s) result(r)
            character(len=*), intent(in) :: s
            character(len=len(adjustl(s))) :: r
        end function
    end interface

contains

    pure function copy_str(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(s)) :: r
        r = s
    end function

    subroutine mod_sub_len_trim(s, a)
        character(len=*), intent(in) :: s
        integer, intent(out) :: a(len_trim(adjustl(s)))
        a = size(a)
    end subroutine

    subroutine mod_sub_index(s, a)
        character(len=*), intent(in) :: s
        integer, intent(out) :: a(index(adjustl(s), 'b'))
        a = size(a)
    end subroutine

    subroutine mod_sub_user_pure(s, a)
        character(len=*), intent(in) :: s
        integer, intent(out) :: a(len(copy_str(s)))
        a = size(a)
    end subroutine

    subroutine mod_sub_char_dummy(s, t)
        character(len=*), intent(in) :: s
        character(len=len(adjustl(s))), intent(out) :: t
        t = adjustl(s)
    end subroutine

    subroutine mod_call_abs(fp)
        procedure(abs_adjustl_fn) :: fp
        if (fp("  ab") /= "ab  ") error stop 5
    end subroutine

end module

program char_call_in_dummy_decl_01
    use char_call_in_dummy_decl_01_mod
    implicit none

    integer :: a4(4), a2(2)
    character(len=4) :: out_s

    call internal_sub("  ab", a4)
    if (any(a4 /= 4)) error stop 1

    call mod_sub_len_trim("  ab  ", a2)
    if (any(a2 /= 2)) error stop 2

    call mod_sub_index("  ab", a2)
    if (any(a2 /= 2)) error stop 3

    a4 = 0
    call mod_sub_user_pure("abcd", a4)
    if (any(a4 /= 4)) error stop 4

    call mod_sub_char_dummy("  ab", out_s)
    if (out_s /= "ab  ") error stop 6

    call h_iface(f_impl)
    call mod_call_abs(f_impl)

    print *, "ok"
contains

    subroutine internal_sub(s, a)
        character(len=*), intent(in) :: s
        integer, intent(out) :: a(len(adjustl(s)))
        a = size(a)
    end subroutine

    function f_impl(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(adjustl(s))) :: r
        r = adjustl(s)
    end function

    subroutine h_iface(fp)
        interface
            function fp(s) result(r)
                character(len=*), intent(in) :: s
                character(len=len(adjustl(s))) :: r
            end function
        end interface
        if (fp("  ab") /= "ab  ") error stop 7
    end subroutine

end program
