program submodule_63
    use submodule_63_m
    implicit none
    call set_x(42)
    call set_arr(7)
    if (x /= 42) error stop 1
    if (any(arr /= 7)) error stop 2
end program
