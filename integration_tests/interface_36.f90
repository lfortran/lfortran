program interface_36
    implicit none
    integer :: b(2)

    call call_dummy_func(f)
    call g("  ab ", b)
    if (any(b /= 2)) error stop
    b = 0
    call call_dummy_sub(g)
    print *, "ok"
contains
    function f(s) result(r)
        character(len=*), intent(in) :: s
        integer :: r(len_trim(adjustl(s)))
        r = size(r)
    end function

    subroutine g(s, a)
        character(len=*), intent(in) :: s
        integer, intent(out) :: a(len_trim(adjustl(s)))
        a = size(a)
    end subroutine

    subroutine call_dummy_func(fp)
        interface
            function fp(s) result(r)
                character(len=*), intent(in) :: s
                integer :: r(len_trim(adjustl(s)))
            end function
        end interface
        integer :: res(2)
        res = fp(" ab ")
        if (size(fp("  ab ")) /= 2) error stop
        if (any(res /= 2)) error stop
    end subroutine

    subroutine call_dummy_sub(gp)
        interface
            subroutine gp(s, a)
                character(len=*), intent(in) :: s
                integer, intent(out) :: a(len_trim(adjustl(s)))
            end subroutine
        end interface
        integer :: local_b(2)
        local_b = 0
        call gp(" ab ", local_b)
        if (any(local_b /= 2)) error stop
    end subroutine
end program
