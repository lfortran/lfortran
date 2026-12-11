program separate_compilation_nameless_enum_02
    use separate_compilation_nameless_enum_02_a
    implicit none
    integer :: v
    v = get_vals_ne02()
    if (v /= 2001) error stop
    print *, "ok"
end program separate_compilation_nameless_enum_02
