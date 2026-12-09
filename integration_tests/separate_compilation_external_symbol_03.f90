program separate_compilation_external_symbol_03
    use sep_comp_ext_sym_03_c
    use sep_comp_ext_sym_03_d
    implicit none
    real :: r_sub, r_fn, r_neg, r_assign, r_ext

    call run_all(r_sub, r_fn, r_neg, r_assign, r_ext)
    if (abs(r_sub - 0.5) > 1.0e-6) error stop 1
    if (abs(r_fn - 0.5) > 1.0e-6) error stop 2
    if (abs(r_neg - (-0.5)) > 1.0e-6) error stop 3
    if (abs(r_assign - 1.25) > 1.0e-6) error stop 4
    if (abs(r_ext - 2.5) > 1.0e-6) error stop 5
end program
