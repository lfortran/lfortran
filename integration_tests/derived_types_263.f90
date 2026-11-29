program derived_types_263
    ! A scalar component of a pointer array reached through pointer
    ! part-refs is an array designator, so elemental operations on it must
    ! be lowered element-wise (#18718).
    implicit none

    type :: interval
        real :: lo, hi
    end type
    type :: node
        type(interval), pointer :: box(:) => null()
        type(node), pointer :: left => null(), right => null()
    end type

    type(node), pointer :: r
    real :: expected_hi(2), expected_lo(2)

    allocate(r)
    allocate(r%box(2))
    allocate(r%left, r%right)
    allocate(r%left%box(2), r%right%box(2))

    r%left%box(1)%hi = 3.0
    r%left%box(2)%hi = 5.0
    r%right%box(1)%hi = 4.0
    r%right%box(2)%hi = 2.0
    r%left%box(1)%lo = 1.0
    r%left%box(2)%lo = 2.0
    r%right%box(1)%lo = 7.0
    r%right%box(2)%lo = 8.0

    call merge_box(r)
    expected_hi = [4.0, 5.0]
    if (any(abs(r%box%hi - expected_hi) > 1.e-6)) error stop
    expected_lo = [1.0, 2.0]
    if (any(abs(r%box%lo - expected_lo) > 1.e-6)) error stop

    r%box%hi = r%left%box%hi
    expected_hi = [3.0, 5.0]
    if (any(abs(r%box%hi - expected_hi) > 1.e-6)) error stop

    print *, 'ok'

contains

    subroutine merge_box(n)
        type(node), pointer, intent(inout) :: n
        n%box%hi = max(n%left%box%hi, n%right%box%hi)
        n%box%lo = min(n%left%box%lo, n%right%box%lo)
    end subroutine

end program derived_types_263
