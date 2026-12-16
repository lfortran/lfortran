module bindc_module_var_01a
    use iso_c_binding, only: c_int, c_double, c_float, c_bool, &
        c_float_complex, c_char, c_ptr, c_null_ptr, c_associated
    implicit none

    type, bind(c) :: bmv01_pair_t
        integer(c_int) :: a
        real(c_double) :: b
    end type

    integer(c_int), bind(c) :: bmv01_iv = 5
    integer(c_int), bind(c) :: bmv01_iv_uninit
    integer(c_int), bind(c, name="bmv01_custom_iv") :: bmv01_iv_named = 11
    integer(c_int), bind(c, name="") :: bmv01_iv_empty = 13
    integer(c_int), bind(c) :: bmv01_ia(3) = [1, 2, 3]
    real(c_double), bind(c) :: bmv01_rv = 2.5_c_double
    logical(c_bool), bind(c) :: bmv01_lv = .true._c_bool
    complex(c_float_complex), bind(c) :: bmv01_zv = (1.0_c_float, 2.0_c_float)
    character(kind=c_char), bind(c) :: bmv01_ch = "Z"
    character(kind=c_char), bind(c) :: bmv01_ch_uninit
    character(kind=c_char), bind(c) :: bmv01_ca(3) = ["a", "b", "c"]
    character(kind=c_char), bind(c) :: bmv01_ca_uninit(2)
    type(bmv01_pair_t), bind(c) :: bmv01_st = bmv01_pair_t(7, 3.5_c_double)
    type(c_ptr), bind(c) :: bmv01_cp = c_null_ptr

contains

    subroutine check_from_mod_a(expected_iv, expected_uninit, expected_named, &
            expected_empty, expected_ia, expected_ch, expected_ca, expected_a)
        integer(c_int), intent(in) :: expected_iv, expected_uninit
        integer(c_int), intent(in) :: expected_named, expected_empty
        integer(c_int), intent(in) :: expected_ia(3), expected_a
        character(kind=c_char), intent(in) :: expected_ch, expected_ca(3)
        if (bmv01_iv /= expected_iv) error stop 101
        if (bmv01_iv_uninit /= expected_uninit) error stop 102
        if (bmv01_iv_named /= expected_named) error stop 103
        if (bmv01_iv_empty /= expected_empty) error stop 104
        if (any(bmv01_ia /= expected_ia)) error stop 105
        if (bmv01_ch /= expected_ch) error stop 106
        if (any(bmv01_ca /= expected_ca)) error stop 107
        if (bmv01_st%a /= expected_a) error stop 108
        if (c_associated(bmv01_cp)) error stop 109
    end subroutine

end module bindc_module_var_01a
