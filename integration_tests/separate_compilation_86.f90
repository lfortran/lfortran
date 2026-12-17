program separate_compilation_86
    use separate_compilation_86a, only: foo, s_lessthan, set_i, block_type, &
        host_param_type
    implicit none
    type(foo), target :: a, b
    call set_i(a, 1)
    call set_i(b, 2)
    if (.not. s_lessthan(a, b)) error stop 1
    if (s_lessthan(b, a)) error stop 2
    if (s_lessthan(a, a)) error stop 3
    if (block_type(b) /= 3) error stop 4
    if (host_param_type(b) /= 106) error stop 5
    print *, "ok"
end program
