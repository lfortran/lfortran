program modfile_struct_const_array_01
    use modfile_struct_const_array_01_m2
    implicit none
    integer :: c(2), n_clear, n, m, buf(5)
    call from_constructor(c)
    if (c(1) /= 2 .or. c(2) /= 4) error stop 1
    call from_scalar(c)
    if (c(1) /= 4 .or. c(2) /= 4) error stop 2
    call from_section(c)
    if (c(1) /= 4 .or. c(2) /= 2) error stop 3
    call from_reshape(c)
    if (c(1) /= 4 .or. c(2) /= 2) error stop 4
    call from_argument(c)
    if (c(1) /= 6 .or. c(2) /= 3) error stop 5
    call from_intrinsic_module(n_clear)
    if (n_clear /= 2) error stop 6
    call from_spec_expr_local(3, n, m)
    if (n /= 5 .or. m /= 5) error stop 7
    call from_spec_expr_dummy(3, buf)
    if (any(buf /= 7)) error stop 8
end program
