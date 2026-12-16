program separate_compilation_78
    use separate_compilation_78_mod, only: check_sub
    implicit none
    character(len=2) :: s
    call check_sub(s)
    if (s /= "el") error stop
    print *, s
end program
