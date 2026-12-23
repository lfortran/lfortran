program separate_compilation_abstract_iface_generic_01
    use separate_compilation_abstract_iface_generic_01_a, only: t
    use separate_compilation_abstract_iface_generic_01_c, only: p_generic, p_ctor, p_op
    implicit none
    integer :: v, out
    type(t) :: a, b, s

    v = 10
    call p_generic(v)
    if (v /= 11) error stop

    a = t(21)
    call p_ctor(a, out)
    if (out /= 42) error stop

    b = t(9)
    call p_op(a, b, s)
    if (s%x /= 30) error stop

    print *, v, out, s%x
end program separate_compilation_abstract_iface_generic_01
