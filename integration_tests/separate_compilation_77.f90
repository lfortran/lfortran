program separate_compilation_77
    use separate_compilation_77a_mod
    implicit none
    if (add_null(41) /= 42) error stop 1
    if (add_offset(32) /= 42) error stop 2
end program separate_compilation_77
