module parameter_40_m
    use iso_c_binding, only: c_int
    implicit none
    integer(c_int), parameter :: max_value = 100_c_int
end module

subroutine parameter_40_init(cb)
    use parameter_40_m, only: max_value
    external cb
    call cb(max_value)
end subroutine

subroutine parameter_40_save_via_bindc()
    use iso_c_binding, only: c_int
    use parameter_40_m, only: max_value
    implicit none
    interface
        subroutine c_save_ref(x) bind(c, name="parameter_40_save_ref")
            import :: c_int
            integer(c_int) :: x
        end subroutine
    end interface
    call c_save_ref(max_value)
end subroutine

subroutine parameter_40_touch()
    integer :: a(2000)
    a = 7
    if (a(1) == 0) print *, a(1)
end subroutine

program parameter_40
    use iso_c_binding, only: c_int
    use parameter_40_m, only: max_value
    implicit none
    interface
        subroutine c_call_init() bind(c, name="parameter_40_call_init")
        end subroutine
        integer(c_int) function c_by_val(x) bind(c, name="parameter_40_by_val")
            import :: c_int
            integer(c_int), value :: x
        end function
        integer(c_int) function c_check() bind(c, name="parameter_40_check")
            import :: c_int
        end function
    end interface

    call c_call_init()
    call parameter_40_save_via_bindc()
    call parameter_40_touch()
    if (c_check() /= 0_c_int) error stop 1
    if (c_by_val(max_value) /= 100_c_int) error stop 2
    print *, "ok"
end program
