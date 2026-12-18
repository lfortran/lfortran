program coarray_atomic_02
    use iso_fortran_env, only: atomic_int_kind
    implicit none
    integer(atomic_int_kind) :: a[*] = 0, old
    integer :: stat
    call atomic_add(a[1], 2)
    call atomic_and(a[1], 3, stat)
    call atomic_or(a[this_image()], 4, stat=stat)
    call atomic_xor(a[1], 1)
    call atomic_fetch_add(a[1], 2, old)
    call atomic_fetch_and(a[1], 3, old, stat)
    call atomic_fetch_or(a[1], 4, old, stat=stat)
    call atomic_fetch_xor(a[1], 1, old)
end program coarray_atomic_02
