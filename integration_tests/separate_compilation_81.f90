program separate_compilation_81
    use separate_compilation_81a_mod, only: slater_spin, add_param, scale_param, &
        scale_r4, xor_param, elem_pow_third, derived_param
    implicit none
    real(8), parameter :: third = 0.5d0
    real(8) :: rho, ex, rv, expected, expected_pi34
    real(8) :: arr(2), arr_out(2)
    real(4) :: r4
    integer :: iv
    logical :: lv

    ! Non-constant runtime value to prevent constant folding at the call site
    rho = 8.0d0
    if (third < 0.0d0) rho = 27.0d0
    call slater_spin(rho, ex)
    expected = 2.0d0
    if (.not. (abs(ex - expected) <= 1.0d-12)) error stop 1
    if (.not. (abs(third - 0.5d0) <= 1.0d-12)) error stop 2

    ! Compile-time constant argument
    call slater_spin(27.0d0, ex)
    if (.not. (abs(ex - 3.0d0) <= 1.0d-12)) error stop 3

    ! Integer and real(8) parameter functions
    iv = add_param(5)
    if (iv /= 15) error stop 4
    rv = scale_param(4.0d0)
    if (.not. (abs(rv - 10.0d0) <= 1.0d-12)) error stop 5

    ! real(4) and logical parameter functions
    r4 = scale_r4(6.0e0)
    if (.not. (abs(r4 - 3.0e0) <= 1.0e-6)) error stop 6
    lv = xor_param(.false.)
    if (.not. lv) error stop 7
    lv = xor_param(.true.)
    if (lv) error stop 8

    ! Elemental function with local parameter
    arr = [8.0d0, 27.0d0]
    arr_out = elem_pow_third(arr)
    if (.not. (abs(arr_out(1) - 2.0d0) <= 1.0d-12)) error stop 9
    if (.not. (abs(arr_out(2) - 3.0d0) <= 1.0d-12)) error stop 10

    ! Parameter whose symbolic initializer uses a non-inline intrinsic (atan)
    rv = derived_param(4.0d0 * atan(1.0d0))
    expected_pi34 = 0.75d0
    if (.not. (abs(rv - expected_pi34) <= 1.0d-12)) error stop 11

    print *, "PASS"
end program separate_compilation_81
