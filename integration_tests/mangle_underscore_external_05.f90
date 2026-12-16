! With --mangle-underscore-external, an external procedure whose name matches
! its generic interface must strip the internal ~genericprocedure suffix before
! appending the trailing underscore (#16167).
program mangle_underscore_external_05
    use mangle_underscore_external_05_mod, only: mue05_sub, mue05_fn
    implicit none
    integer :: k
    real :: x

    k = 5
    call mue05_sub(k)
    if (k /= 6) error stop 1

    call mue05_sub(k, opt=.true.)
    if (k /= 16) error stop 2

    x = 1.0
    call mue05_sub(x)
    if (abs(x - 3.5) > 1e-6) error stop 3

    if (mue05_fn(k) /= 48) error stop 4

    print *, k, x, mue05_fn(k)
end program
