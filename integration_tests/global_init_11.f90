program global_init_11
    use global_init_11_m2, only: global_init_11_check
    implicit none

    call global_init_11_check(1)
    call global_init_11_check(2)
    print *, "ok"
end program global_init_11
