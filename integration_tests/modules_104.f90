program modules_104
    use modules_104_m2, only: initialize, run, use_helper
    implicit none
    integer :: x

    x = 0
    call initialize(x)
    if (x /= 11) error stop
    call run(x)
    if (x /= 33) error stop
    if (use_helper(4) /= 20) error stop

    print *, "ok"
end program
