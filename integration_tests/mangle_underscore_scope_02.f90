program mangle_underscore_scope_02
    use mangle_underscore_scope_02_m, only: t
    implicit none
    type(t) :: x
    x%n = 3
    if (x%n /= 3) error stop
    print *, x%n
end program
