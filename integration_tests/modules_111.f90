program modules_111
    use modules_111_m3, only: init, mod_p, mod_nested_p
    use modules_111_m1, only: kernel, nested_kernel, sys_t
    implicit none
    procedure(kernel), pointer :: p
    procedure(nested_kernel), pointer :: np
    type(sys_t) :: sys
    real(8) :: x(2)

    x = [1.0d0, 2.0d0]
    call init(p, np)
    call p(sys, x)
    if (any(x /= [2.0d0, 4.0d0])) error stop 1

    call mod_p(sys, x)
    if (any(x /= [4.0d0, 8.0d0])) error stop 2

    call np(sys, x)
    if (any(x /= [12.0d0, 24.0d0])) error stop 3

    call mod_nested_p(sys, x)
    if (any(x /= [36.0d0, 72.0d0])) error stop 4
end program modules_111
