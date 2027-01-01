program modules_110
    use m110_a
    use m110_a_b
    implicit none
    if (b_c() /= 11) error stop 1
    if (c() /= 22) error stop 2
    if (b_c_var /= 10) error stop 3
    if (c_var /= 20) error stop 4
    print *, b_c(), c(), b_c_var, c_var
end program
