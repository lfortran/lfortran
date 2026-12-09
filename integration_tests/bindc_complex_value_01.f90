module bindc_complex_value_01_mod
    use iso_c_binding, only: c_float_complex, c_double_complex, c_float, c_double
    implicit none

    type :: holder_t
        complex(c_float_complex) :: z4
        complex(c_double_complex) :: z8
        complex(c_float_complex) :: arr4(2)
        complex(c_double_complex) :: arr8(2)
    end type holder_t

contains

    subroutine check_c4_val(z, exp_re, exp_im) bind(c)
        complex(c_float_complex), value :: z
        real(c_float), value :: exp_re, exp_im
        if (abs(real(z) - exp_re) > 1.0e-6_c_float) error stop 1
        if (abs(aimag(z) - exp_im) > 1.0e-6_c_float) error stop 2
    end subroutine check_c4_val

    subroutine check_c4_val_in(z, exp_re, exp_im) bind(c)
        complex(c_float_complex), value, intent(in) :: z
        real(c_float), value, intent(in) :: exp_re, exp_im
        if (abs(real(z) - exp_re) > 1.0e-6_c_float) error stop 3
        if (abs(aimag(z) - exp_im) > 1.0e-6_c_float) error stop 4
    end subroutine check_c4_val_in

    real(c_float) function sum_c4_parts(z) bind(c)
        complex(c_float_complex), value :: z
        sum_c4_parts = real(z) + aimag(z)
    end function sum_c4_parts

    subroutine check_c8_val(z, exp_re, exp_im) bind(c)
        complex(c_double_complex), value :: z
        real(c_double), value :: exp_re, exp_im
        if (abs(real(z) - exp_re) > 1.0e-12_c_double) error stop 5
        if (abs(aimag(z) - exp_im) > 1.0e-12_c_double) error stop 6
    end subroutine check_c8_val

    real(c_double) function sum_c8_parts(z) bind(c)
        complex(c_double_complex), value :: z
        sum_c8_parts = real(z) + aimag(z)
    end function sum_c8_parts

end module bindc_complex_value_01_mod

program bindc_complex_value_01
    use iso_c_binding, only: c_float_complex, c_double_complex, c_float, c_double
    use bindc_complex_value_01_mod
    implicit none

    complex(c_float_complex) :: s4, arr4_1d(2), arr4_2d(2, 2)
    complex(c_float_complex), allocatable :: alloc4(:)
    complex(c_double_complex) :: s8, arr8_1d(2), arr8_2d(2, 2)
    complex(c_double_complex), allocatable :: alloc8(:)
    type(holder_t) :: h, h_arr(2)
    integer :: i, j

    s4 = (1.25_c_float, -2.5_c_float)
    arr4_1d(1) = (1.5_c_float, -2.25_c_float)
    arr4_1d(2) = (3.75_c_float, 4.5_c_float)
    arr4_2d(1, 1) = (0.5_c_float, 1.5_c_float)
    arr4_2d(2, 1) = (2.5_c_float, -3.5_c_float)
    arr4_2d(1, 2) = (-4.5_c_float, 5.5_c_float)
    arr4_2d(2, 2) = (6.5_c_float, -7.5_c_float)
    allocate(alloc4(2))
    alloc4(1) = (8.25_c_float, -9.5_c_float)
    alloc4(2) = (-10.25_c_float, 11.75_c_float)

    s8 = (1.25_c_double, -2.5_c_double)
    arr8_1d(1) = (1.5_c_double, -2.25_c_double)
    arr8_1d(2) = (3.75_c_double, 4.5_c_double)
    arr8_2d(1, 1) = (0.5_c_double, 1.5_c_double)
    arr8_2d(2, 1) = (2.5_c_double, -3.5_c_double)
    arr8_2d(1, 2) = (-4.5_c_double, 5.5_c_double)
    arr8_2d(2, 2) = (6.5_c_double, -7.5_c_double)
    allocate(alloc8(2))
    alloc8(1) = (8.25_c_double, -9.5_c_double)
    alloc8(2) = (-10.25_c_double, 11.75_c_double)

    h%z4 = (5.25_c_float, -6.75_c_float)
    h%z8 = (5.25_c_double, -6.75_c_double)
    h%arr4(1) = (7.25_c_float, 8.5_c_float)
    h%arr4(2) = (-9.25_c_float, 10.5_c_float)
    h%arr8(1) = (7.25_c_double, 8.5_c_double)
    h%arr8(2) = (-9.25_c_double, 10.5_c_double)
    h_arr(1)%z4 = (12.5_c_float, -13.25_c_float)
    h_arr(2)%z4 = (-14.5_c_float, 15.75_c_float)
    h_arr(1)%z8 = (12.5_c_double, -13.25_c_double)
    h_arr(2)%z8 = (-14.5_c_double, 15.75_c_double)

    ! Var_t
    call check_c4_val(s4, 1.25_c_float, -2.5_c_float)
    call check_c4_val_in(s4, 1.25_c_float, -2.5_c_float)
    call check_c8_val(s8, 1.25_c_double, -2.5_c_double)

    ! ArrayItem_t (1D, 2D, allocatable)
    i = 2
    j = 1
    call check_c4_val(arr4_1d(i), 3.75_c_float, 4.5_c_float)
    call check_c4_val_in(arr4_1d(1), 1.5_c_float, -2.25_c_float)
    call check_c4_val(arr4_2d(i, j), 2.5_c_float, -3.5_c_float)
    call check_c4_val(alloc4(i), -10.25_c_float, 11.75_c_float)
    if (abs(sum_c4_parts(arr4_1d(i)) - 8.25_c_float) > 1.0e-6_c_float) error stop 7

    call check_c8_val(arr8_1d(i), 3.75_c_double, 4.5_c_double)
    call check_c8_val(arr8_2d(i, j), 2.5_c_double, -3.5_c_double)
    call check_c8_val(alloc8(i), -10.25_c_double, 11.75_c_double)
    if (abs(sum_c8_parts(arr8_1d(i)) - 8.25_c_double) > 1.0e-12_c_double) error stop 8

    ! StructInstanceMember_t (scalar, array-of-struct, array component element)
    call check_c4_val(h%z4, 5.25_c_float, -6.75_c_float)
    call check_c4_val_in(h%z4, 5.25_c_float, -6.75_c_float)
    call check_c4_val(h_arr(i)%z4, -14.5_c_float, 15.75_c_float)
    call check_c4_val(h%arr4(i), -9.25_c_float, 10.5_c_float)
    if (abs(sum_c4_parts(h%z4) - (-1.5_c_float)) > 1.0e-6_c_float) error stop 9

    call check_c8_val(h%z8, 5.25_c_double, -6.75_c_double)
    call check_c8_val(h_arr(i)%z8, -14.5_c_double, 15.75_c_double)
    call check_c8_val(h%arr8(i), -9.25_c_double, 10.5_c_double)
    if (abs(sum_c8_parts(h%z8) - (-1.5_c_double)) > 1.0e-12_c_double) error stop 10

    deallocate(alloc4, alloc8)
    print *, "ok"
end program bindc_complex_value_01
