module implicit_interface_130_m1
    implicit none
    integer :: shadow_name = 99
    external :: my_null_fn
end module implicit_interface_130_m1

module implicit_interface_130_m2
    use implicit_interface_130_m1
    implicit none
    interface
        subroutine foo_130(my_null_fn, val)
            implicit none
            external :: my_null_fn
            integer, intent(inout) :: val
        end subroutine foo_130
        subroutine bar_130(shadow_name, val)
            implicit none
            external :: shadow_name
            integer, intent(inout) :: val
        end subroutine bar_130
    end interface
contains
    subroutine call_ext_130(val)
        integer, intent(inout) :: val
        external :: my_null_fn
        call my_null_fn(val)
    end subroutine call_ext_130
end module implicit_interface_130_m2

subroutine my_null_fn(val)
    implicit none
    integer, intent(inout) :: val
    val = val + 10
end subroutine my_null_fn

subroutine foo_130(my_null_fn, val)
    implicit none
    external :: my_null_fn
    integer, intent(inout) :: val
    call my_null_fn(val)
end subroutine foo_130

subroutine bar_130(shadow_name, val)
    implicit none
    external :: shadow_name
    integer, intent(inout) :: val
    call shadow_name(val)
end subroutine bar_130

program implicit_interface_130
    use implicit_interface_130_m2
    implicit none
    integer :: x

    x = 1
    call foo_130(my_null_fn, x)
    if (x /= 11) error stop

    call bar_130(my_null_fn, x)
    if (x /= 21) error stop

    call call_ext_130(x)
    if (x /= 31) error stop

    if (shadow_name /= 99) error stop
    print *, "ok", x
end program implicit_interface_130
