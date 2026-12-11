program separate_compilation_nameless_enum_01
    use separate_compilation_nameless_enum_01c
    implicit none
    if (red /= 1) error stop
    if (green /= 2) error stop
    if (small /= 10) error stop
    if (large /= 20) error stop
    if (red2 /= 100) error stop
    if (blue /= 30) error stop
    if (own_val /= 42) error stop
    if (get_sum() /= 205) error stop
    print *, "ok"
end program separate_compilation_nameless_enum_01
