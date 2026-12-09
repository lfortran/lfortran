module parameter_40_m
    use iso_c_binding, only: c_int, c_ptr, c_null_ptr
    implicit none
    integer(c_int), parameter :: max_value = 100_c_int
    type(c_ptr), parameter :: p_null = c_null_ptr
end module

subroutine parameter_40_use_local_same_as_c_fn()
    implicit none
    ! Local parameter sharing a name with a later bind(c) C function must not
    ! collide with LLVM's external declaration of `@parameter_40_target_fn`.
    integer, parameter :: parameter_40_target_fn = 7
    call parameter_40_check_int(parameter_40_target_fn)
contains
    subroutine parameter_40_check_int(x)
        integer, intent(in) :: x
        if (x /= 7) error stop 10
    end subroutine
end subroutine

subroutine parameter_40_init(cb)
    use parameter_40_m, only: max_value
    external cb
    call cb(max_value)
end subroutine

subroutine parameter_40_init_cptr(cb)
    use parameter_40_m, only: p_null
    external cb
    call cb(p_null)
end subroutine

subroutine parameter_40_save_via_bindc()
    use iso_c_binding, only: c_int, c_ptr
    use parameter_40_m, only: max_value, p_null
    implicit none
    interface
        subroutine c_save_ref(x) bind(c, name="parameter_40_save_ref")
            import :: c_int
            integer(c_int) :: x
        end subroutine
        subroutine c_save_cptr_ref(p) bind(c, name="parameter_40_save_cptr_ref")
            import :: c_ptr
            type(c_ptr) :: p
        end subroutine
    end interface
    call c_save_ref(max_value)
    call c_save_cptr_ref(p_null)
end subroutine

subroutine parameter_40_touch()
    integer :: a(2000)
    a = 7
    if (a(1) == 0) print *, a(1)
end subroutine

program parameter_40
    use iso_c_binding, only: c_int, c_ptr
    use parameter_40_m, only: max_value, p_null
    implicit none
    interface
        subroutine c_call_init() bind(c, name="parameter_40_call_init")
        end subroutine
        integer(c_int) function c_by_val(x) bind(c, name="parameter_40_by_val")
            import :: c_int
            integer(c_int), value :: x
        end function
        integer(c_int) function c_cptr_val(p) bind(c, name="parameter_40_cptr_val")
            import :: c_int, c_ptr
            type(c_ptr), value :: p
        end function
        integer(c_int) function c_target_fn() bind(c, name="parameter_40_target_fn")
            import :: c_int
        end function
        integer(c_int) function c_check() bind(c, name="parameter_40_check")
            import :: c_int
        end function
    end interface

    call parameter_40_use_local_same_as_c_fn()
    call c_call_init()
    call parameter_40_save_via_bindc()
    call parameter_40_touch()
    if (c_check() /= 0_c_int) error stop 1
    if (c_by_val(max_value) /= 100_c_int) error stop 2
    if (c_cptr_val(p_null) /= 0_c_int) error stop 3
    if (c_target_fn() /= 42_c_int) error stop 4
    print *, "ok"
end program
