program bindc_module_var_01
    use iso_c_binding, only: c_double, c_float, c_associated
    use bindc_module_var_01a
    use bindc_module_var_01b
    implicit none

    if (bmv01_iv /= 5) error stop 1
    if (bmv01_iv_named /= 11) error stop 2
    if (bmv01_iv_empty /= 13) error stop 3
    if (any(bmv01_ia /= [1, 2, 3])) error stop 4
    if (bmv01_rv /= 2.5_c_double) error stop 5
    if (.not. bmv01_lv) error stop 6
    if (bmv01_zv /= (1.0_c_float, 2.0_c_float)) error stop 7
    if (bmv01_ch /= "Z") error stop 8
    if (any(bmv01_ca /= ["a", "b", "c"])) error stop 9
    if (bmv01_st%a /= 7 .or. bmv01_st%b /= 3.5_c_double) error stop 10
    if (c_associated(bmv01_cp)) error stop 11
    if (bmv01_jv /= 21) error stop 12

    call bump_from_mod_b()

    if (bmv01_iv /= 15) error stop 21
    if (bmv01_iv_uninit /= 42) error stop 22
    if (bmv01_iv_named /= 13) error stop 23
    if (bmv01_iv_empty /= 16) error stop 24
    if (any(bmv01_ia /= [11, 22, 33])) error stop 25
    if (bmv01_ch /= "Q") error stop 26
    if (bmv01_ch_uninit /= "K") error stop 27
    if (any(bmv01_ca /= ["x", "y", "z"])) error stop 28
    if (any(bmv01_ca_uninit /= ["m", "n"])) error stop 29
    if (bmv01_st%a /= 107) error stop 30
    if (bmv01_jv /= 22) error stop 31

    call check_from_mod_a(15, 42, 13, 16, [11, 22, 33], "Q", ["x", "y", "z"], 107)

    bmv01_iv = 99
    bmv01_ch = "W"
    bmv01_ca(2) = "!"
    call check_from_mod_a(99, 42, 13, 16, [11, 22, 33], "W", ["x", "!", "z"], 107)
end program bindc_module_var_01
