program separate_compilation_86
    use separate_compilation_86a, only: foo, s_lessthan
    implicit none
    type(foo), target :: a, b
    a%i = 1
    b%i = 2
    if (.not. s_lessthan(a, b)) error stop 1
    if (s_lessthan(b, a)) error stop 2
    if (s_lessthan(a, a)) error stop 3
    print *, "ok"
end program
