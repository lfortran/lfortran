program submodule_75
    use submodule_75_m, only: f
    use submodule_75_s, only: sval
    implicit none
    integer :: x
    call f(x)
    if (x /= 13) error stop 1
    if (sval /= 7) error stop 2
    print *, x, sval
end program
