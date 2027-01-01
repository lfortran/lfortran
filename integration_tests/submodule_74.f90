program submodule_74
    use submodule_74_mod
    implicit none
    if (geta() /= 40) error stop
    call bump(2)
    if (geta() /= 42) error stop
    print *, geta()
end program
