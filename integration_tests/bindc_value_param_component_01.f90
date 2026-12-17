module bindc_value_param_component_01_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_bool, &
        c_double_complex
    implicit none

    type :: handle
        integer(c_int) :: val
    end type

    type :: mixed
        real(c_double) :: r
        logical(c_bool) :: l
        complex(c_double_complex) :: zd
    end type

    type :: outer
        type(handle) :: inner
    end type

    type(handle), parameter :: hnull = handle(201326592)
    type(mixed), parameter :: mnull = mixed(2.5_c_double, .true._c_bool, &
        (1.0_c_double, 2.0_c_double))
    type(outer), parameter :: onull = outer(handle(7))
    type(handle), parameter :: harr(3) = [handle(1), handle(2), handle(3)]

    integer(c_int) :: received = 0

contains

    integer(c_int) function get_int(x) bind(c)
        integer(c_int), value :: x
        get_int = x
    end function

    subroutine set_int(x) bind(c)
        integer(c_int), value :: x
        received = x
    end subroutine

    real(c_double) function get_real(x) bind(c)
        real(c_double), value :: x
        get_real = x
    end function

    logical(c_bool) function get_logical(x) bind(c)
        logical(c_bool), value :: x
        get_logical = x
    end function

    complex(c_double_complex) function get_double_complex(x) bind(c)
        complex(c_double_complex), value :: x
        get_double_complex = x
    end function

end module

program bindc_value_param_component_01
    use bindc_value_param_component_01_mod
    implicit none

    type :: local_t
        integer(c_int) :: v
    end type
    type(local_t), parameter :: c = local_t(42)

    if (get_int(c%v) /= 42) error stop 1
    if (get_int(hnull%val) /= 201326592) error stop 2
    if (get_int((hnull%val)) /= 201326592) error stop 3
    if (get_int(onull%inner%val) /= 7) error stop 4
    if (get_int(harr(2)%val) /= 2) error stop 5

    call set_int(hnull%val)
    if (received /= 201326592) error stop 6
    call set_int(c%v)
    if (received /= 42) error stop 7

    if (get_real(mnull%r) /= 2.5_c_double) error stop 8
    if (.not. get_logical(mnull%l)) error stop 9
    if (get_double_complex(mnull%zd) /= (1.0_c_double, 2.0_c_double)) error stop 10

    print *, "ok"
end program
