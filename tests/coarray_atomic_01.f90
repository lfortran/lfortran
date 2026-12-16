program coarray_atomic_01
    use iso_fortran_env, only: atomic_int_kind
    implicit none
    integer(atomic_int_kind) :: a[*], v
    integer :: s
    a = 0
    sync all
    call atomic_define(a[1], 5_atomic_int_kind)
    call atomic_define(a[1], 6, s)
    call atomic_ref(v, a[1])
    call atomic_ref(v, a[this_image()], s)
    print *, v
end program
