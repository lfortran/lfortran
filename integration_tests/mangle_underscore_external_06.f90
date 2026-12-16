! With --mangle-underscore-external, implicit/EXTERNAL and non-bind(C)
! procedures get a trailing underscore while explicit bind(C) and
! bind(C, name=...) procedures keep their unmangled C names (#9480).
subroutine mue06_def_c(x) bind(c)
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    integer(c_int), intent(inout) :: x
    x = x + 3
end subroutine

subroutine mue06_def_f(x)
    implicit none
    integer, intent(inout) :: x
    x = x + 4
end subroutine

program mangle_underscore_external_06
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    external :: mue06_imp
    integer, external :: mue06_imp_fn
    interface
        subroutine mue06_exp(x)
            integer, intent(inout) :: x
        end subroutine
        subroutine mue06_bindc(x) bind(c)
            import :: c_int
            integer(c_int), intent(inout) :: x
        end subroutine
        subroutine mue06_alias(x) bind(c, name="mue06_custom")
            import :: c_int
            integer(c_int), intent(inout) :: x
        end subroutine
        integer(c_int) function mue06_call_back() bind(c)
            import :: c_int
        end function
    end interface
    integer(c_int) :: v, r

    v = 0
    call mue06_imp(v)
    v = mue06_imp_fn(v)
    call mue06_exp(v)
    call mue06_bindc(v)
    call mue06_alias(v)
    r = mue06_call_back()

    if (v /= 1113) error stop 1
    if (r /= 7) error stop 2
    print *, "ok"
end program
