! Separate module procedures (1-level and 2-level submodules) compiled
! separately with --separate-compilation --mangle=all,underscore (#16168).
program mangle_underscore_12
    use mangle_underscore_12_m, only: sepm, sepf, call_from_mod
    implicit none
    integer :: k

    k = 0
    call sepm(k)
    if (k /= 4) error stop 1

    call call_from_mod(k)
    if (k /= 8) error stop 2

    if (sepf(k) /= 31) error stop 3

    print *, k, sepf(k)
end program
