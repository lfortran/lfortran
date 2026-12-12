module bindc_module_var_01b
    use iso_c_binding, only: c_int, c_char
    use bindc_module_var_01a
    implicit none

    integer(c_int), bind(c) :: bmv01_jv = 21

contains

    subroutine bump_from_mod_b()
        bmv01_iv = bmv01_iv + 10
        bmv01_iv_uninit = 42
        bmv01_iv_named = bmv01_iv_named + 2
        bmv01_iv_empty = bmv01_iv_empty + 3
        bmv01_ia = bmv01_ia + [10, 20, 30]
        bmv01_ch = "Q"
        bmv01_ch_uninit = "K"
        bmv01_ca = ["x", "y", "z"]
        bmv01_ca_uninit = ["m", "n"]
        bmv01_st%a = bmv01_st%a + 100
        bmv01_jv = bmv01_jv + 1
    end subroutine

end module bindc_module_var_01b
