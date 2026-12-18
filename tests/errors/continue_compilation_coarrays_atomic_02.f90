program continue_compilation_coarrays_atomic_02
    use iso_fortran_env, only: atomic_int_kind, atomic_logical_kind
    implicit none
    integer(atomic_int_kind) :: a[*] = 0
    integer :: old4
    logical(atomic_logical_kind) :: la[*]
    ! atom without a coindex
    call atomic_add(a, 1)
    ! old of the wrong kind
    call atomic_fetch_add(a[1], 1, old4)
    ! value is not an integer
    call atomic_or(a[1], 1.0)
    ! logical atom
    call atomic_xor(la[1], 1)
end program continue_compilation_coarrays_atomic_02
