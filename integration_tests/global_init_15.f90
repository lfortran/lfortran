program global_init_15
    use global_init_15_m
    implicit none
    if (a(1) /= 5 .or. a(n) /= 5) error stop 1
    if (check_priv() /= 3) error stop 2
end program global_init_15
