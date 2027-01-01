program derived_types_array_const_mod_01
    use derived_types_array_const_mod_01_m2, only: a2
    implicit none
    if (a2(1, 1)%inn%a /= 10) error stop
    if (a2(2, 1)%inn%a /= 20) error stop
    print *, a2(1, 1)%inn%a, a2(2, 1)%inn%a
end program
