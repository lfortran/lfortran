! `transfer` of a scalar derived type (including with a pointer component) or
! other multi-element scalar to an array mold (#17786).
program transfer_51
    use iso_c_binding, only: c_int
    implicit none

    type :: pair
        integer :: a, b
    end type pair

    type, extends(pair) :: triple
        integer :: c
    end type triple

    type :: payload
        real(8), allocatable :: y(:)
    end type payload

    type :: wrap
        type(payload), pointer :: p
    end type wrap

    type(pair) :: p, p2, pt(1)
    type(triple) :: tr
    type(wrap) :: w, w2
    integer :: bits(2), lb(-1:0), sec(4), small_bits(1), big_bits(3), zero_bits(0)
    integer :: n_sz
    integer, allocatable :: abits(:)
    integer(c_int) :: wbits(2)
    complex(4) :: z, z2
    integer(4) :: cbits(2)
    integer(8) :: x8
    integer(4) :: elem(2), first_half

    ! 1. Reduced case: scalar derived type -> integer array mold and round-trip
    p = pair(1, 2)
    bits = 0
    bits = transfer(p, bits)
    if (bits(1) /= 1 .or. bits(2) /= 2) error stop 1
    p2 = pair(0, 0)
    p2 = transfer(bits, p2)
    if (p2%a /= 1 .or. p2%b /= 2) error stop 2

    ! 2. Original issue #17786: derived type with pointer component to
    !    payload containing allocatable array, round-tripped via c_int array
    allocate(w%p)
    allocate(w%p%y(2))
    w%p%y(1) = 1.5d0
    w%p%y(2) = 2.5d0
    wbits = transfer(w, wbits)
    w2 = transfer(wbits, w2)
    if (.not. associated(w2%p)) error stop 3
    if (.not. allocated(w2%p%y)) error stop 4
    if (size(w2%p%y) /= 2) error stop 5
    if (w2%p%y(1) /= 1.5d0) error stop 6
    if (w2%p%y(2) /= 2.5d0) error stop 7
    deallocate(w%p%y)
    deallocate(w%p)

    ! 3. Complex(4) (8 bytes, kind 4) -> integer(4) array (4 bytes, kind 4)
    z = (1.25, -3.5)
    cbits = transfer(z, cbits)
    z2 = transfer(cbits, z2)
    if (z2 /= z) error stop 8

    ! 4. Non-1 lower bound target
    lb = 0
    lb = transfer(p, lb)
    if (lb(-1) /= 1 .or. lb(0) /= 2) error stop 9

    ! 5. SIZE= argument: smaller, exact, and larger than source
    small_bits = transfer(p, 0, 1)
    if (small_bits(1) /= 1) error stop 10
    bits = 0
    bits = transfer(p, 0, 2)
    if (bits(1) /= 1 .or. bits(2) /= 2) error stop 11
    big_bits = -1
    big_bits = transfer(p, 0, 3)
    if (big_bits(1) /= 1 .or. big_bits(2) /= 2) error stop 12

    ! 6. Allocatable array target
    allocate(abits(2))
    abits = 0
    abits = transfer(p, abits)
    if (abits(1) /= 1 .or. abits(2) /= 2) error stop 13
    deallocate(abits)

    ! 7. Strided array section target (must not clobber skipped elements)
    sec = [99, 88, 77, 66]
    sec(1:4:2) = transfer(p, [0])
    if (sec(1) /= 1 .or. sec(2) /= 88 .or. sec(3) /= 2 .or. sec(4) /= 66) error stop 14

    ! 8. Assumed-shape dummy target (both contiguous and strided actuals)
    bits = 0
    call fill_assumed(p, bits)
    if (bits(1) /= 1 .or. bits(2) /= 2) error stop 15
    sec = [99, 88, 77, 66]
    call fill_assumed(p, sec(1:4:2))
    if (sec(1) /= 1 .or. sec(2) /= 88 .or. sec(3) /= 2 .or. sec(4) /= 66) error stop 16

    ! 9. transfer(struct, array_mold) passed directly as an expression
    call check_arr(transfer(p, [0]))

    ! 10. Scalar transfer assigned to a single array element (index /= lbound)
    !     must still read the leading bytes of source, not index by element pos.
    x8 = transfer([11_4, 22_4], 0_8)
    first_half = transfer(x8, 0_4)
    elem = 0
    elem(2) = transfer(x8, 0_4)
    if (elem(1) /= 0 .or. elem(2) /= first_half) error stop 17

    ! 11. Scalar-result transfer broadcast to an array target
    bits = 0
    bits = transfer(x8, 0_4)
    if (bits(1) /= first_half .or. bits(2) /= first_half) error stop 20

    ! 12. Overlapping source and destination (memmove safety)
    pt(1) = pair(3, 4)
    pt = transfer(pt(1), pt)
    if (pt(1)%a /= 3 .or. pt(1)%b /= 4) error stop 21

    ! 13. Zero-length fixed-size target with SIZE=0
    zero_bits = transfer(p, [0], 0)
    if (size(zero_bits) /= 0) error stop 22

    ! 14. Runtime SIZE= into strided section (allocatable temporary path)
    n_sz = 2
    sec = [99, 88, 77, 66]
    sec(1:4:2) = transfer(p, [0], n_sz)
    if (sec(1) /= 1 .or. sec(2) /= 88 .or. sec(3) /= 2 .or. sec(4) /= 66) error stop 23

    ! 15. Extended derived type source passed as an expression
    tr%a = 10
    tr%b = 20
    tr%c = 30
    call check_triple(transfer(tr, [0]))

    print *, "ok"
contains
    subroutine fill_assumed(src, dst)
        type(pair), intent(in) :: src
        integer, intent(out) :: dst(:)
        dst = transfer(src, dst)
    end subroutine fill_assumed

    subroutine check_arr(arr)
        integer, intent(in) :: arr(:)
        if (size(arr) /= 2) error stop 18
        if (arr(1) /= 1 .or. arr(2) /= 2) error stop 19
    end subroutine check_arr

    subroutine check_triple(arr)
        integer, intent(in) :: arr(:)
        if (size(arr) /= 3) error stop 24
        if (arr(1) /= 10 .or. arr(2) /= 20 .or. arr(3) /= 30) error stop 25
    end subroutine check_triple
end program transfer_51
