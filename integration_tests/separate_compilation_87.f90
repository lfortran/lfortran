! The store to x%a before the call is read by `use_it`, whose body is not
! in the module file: it must not be removed as a dead store.
program separate_compilation_87
    use separate_compilation_87a, only: t, use_it
    implicit none
    type(t) :: x
    real :: s
    x%a = 1.0
    call use_it(x, s)
    x%a = 2.0
    if (abs(s - 4.0) > 1e-6) error stop 1
    if (abs(sum(x%a) - 8.0) > 1e-6) error stop 2
    print *, s
end program
