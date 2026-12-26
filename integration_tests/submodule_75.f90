program submodule_75
    use submodule_75_mod
    implicit none
    type(child_t) :: c
    real :: x(3), y(3)

    x = [1.0, 2.0, 3.0]
    call scale_by_member(c, x, y)
    if (any(abs(y - [2.0, 4.0, 6.0]) > 1.0e-6)) error stop 1

    call scale_by_mod_var(x, y)
    if (any(abs(y - [3.0, 6.0, 9.0]) > 1.0e-6)) error stop 2
end program submodule_75
