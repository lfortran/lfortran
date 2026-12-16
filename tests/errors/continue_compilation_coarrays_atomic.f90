program continue_compilation_coarrays_atomic
    use iso_fortran_env, only: atomic_int_kind
    implicit none
    integer :: b[*], s
    integer(atomic_int_kind) :: a[*], ca(3)[*], v
    integer(4) :: v4
    integer(8) :: s8
    logical(8) :: l[*]
    ! atom is not integer(atomic_int_kind)
    call atomic_define(b[1], 1)
    ! atom without a coindex
    call atomic_define(a, 1_atomic_int_kind)
    ! atom is an array element
    call atomic_define(ca(2)[1], 1_atomic_int_kind)
    ! value of atomic_ref is not of kind atomic_int_kind
    call atomic_ref(v4, a[1])
    ! value is not an integer
    call atomic_define(a[1], 1.0)
    ! stat is not a default integer
    call atomic_define(a[1], 1, s8)
    ! wrong number of arguments
    call atomic_define(a[1])
    ! logical atom
    call atomic_define(l[1], .true.)
end program
