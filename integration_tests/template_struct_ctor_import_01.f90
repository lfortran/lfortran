program template_struct_ctor_import_01
    use template_struct_ctor_import_01_m2, only: holder, d1, &
        make_d1_runtime, make_d0_runtime, direct_ctor, use_params
    implicit none
    type(holder) :: h
    type(d1) :: local_d1

    local_d1%y = 3.5
    if (abs(local_d1%y - 3.5) > 1e-6) error stop 1
    if (h%c%x /= 11) error stop 2
    if (h%d%a /= 13) error stop 3
    if (make_d1_runtime(0, 10) /= 10) error stop 4
    if (make_d0_runtime(0, 20) /= 20) error stop 5
    if (direct_ctor(0, 5) /= 5 + 6 + 10 + 20) error stop 6
    if (use_params(0, 1) /= 42 + 7 + 10 + 5 + 1) error stop 7
    print *, "ok"
end program
