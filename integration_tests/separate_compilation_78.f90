! Two units that call a procedure of a used module each define the helper
! that evaluates its result length; with --mangle-underscore the helpers have
! the same name in both units, which must still link (#19708)
program separate_compilation_78
    use separate_compilation_78a, only: trimmed
    use separate_compilation_78b, only: n_b
    implicit none
    character(len=8) :: s
    s = "  ab   "
    if (n_b(s) /= 2) error stop
    if (len(trimmed(s)) /= 2) error stop
    if (trimmed(s) /= "ab") error stop
    print *, "ok"
end program
