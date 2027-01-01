program legacy_array_sections_43
    implicit none

    type :: holder_t
        integer :: keep(10)
    end type

    integer :: keep(10)
    integer, allocatable :: ak(:), a(:)
    integer :: fixed_a(5)
    type(holder_t) :: h

    ! Case 1: plain array element keep(1) -> k(1), so k(2) == keep(2) == 5
    keep = 0
    keep(2) = 5
    allocate(a(5))
    a = 1
    call sub(keep(1), a)
    if (any(a /= 2)) error stop 1

    ! Case 2: offset array element keep(2) -> k(1), so k(2) == keep(3) == 4
    keep = 0
    keep(2) = 99
    keep(3) = 4
    deallocate(a)
    allocate(a(4))
    a = 10
    call sub(keep(2), a)
    if (any(a /= 11)) error stop 2

    ! Case 3: derived-type fixed-size array component element h%keep(1)
    h%keep = 0
    h%keep(2) = 3
    deallocate(a)
    allocate(a(3))
    a = 7
    call sub(h%keep(1), a)
    if (any(a /= 8)) error stop 3

    ! Case 4: allocatable array element ak(2) -> k(1), so k(2) == ak(3) == 5
    allocate(ak(6))
    ak = 0
    ak(3) = 5
    fixed_a = 20
    call sub(ak(2), fixed_a)
    if (any(fixed_a /= 21)) error stop 4

    print *, "ok"
contains
    subroutine sub(k, x)
        integer, intent(in) :: k(5)
        integer, intent(inout) :: x(k(2))
        x = x + 1
    end subroutine
end program
