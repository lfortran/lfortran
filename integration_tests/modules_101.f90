program modules_101
    ! Under separate compilation, a unit that calls procedures of a used
    ! module whose dummy or local is declared with a call to a procedure of
    ! another module compiles (#19708).
    use modules_101_m2, only: viadecl, viadummy
    implicit none
    if (viadecl("  abc ") /= 3) error stop
    if (viadecl("xy") /= 2) error stop
    if (viadummy("  abc ", 3, [1, 2, 3]) /= 9) error stop
    print *, "ok"
end program
