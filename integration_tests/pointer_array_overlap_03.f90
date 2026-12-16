! Test overlapping array assignments where the LHS is a derived-type
! pointer component (Fortran 2018 10.2.1.3). Kept llvm-only because
! GFortran 15.3.0 misses aliasing through derived-type pointer components.
program pointer_array_overlap_03
    implicit none

    type :: holder_t
        real, pointer :: p(:) => null()
    end type

    type :: box_t
        real :: a(8)
    end type

    integer :: i
    real, target :: t(8)
    real, pointer :: p1(:)
    type(holder_t) :: h1, h2, arr(2)
    type(box_t), target :: s

    h1%p => t(1:7)
    h2%p => t(2:8)

    t = [(real(i), i = 1, 8)]
    h2%p = h1%p
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 1

    t = [(real(i), i = 1, 8)]
    h2%p = h1%p * 2.0
    if (any(t /= [1.0, 2.0, 4.0, 6.0, 8.0, 10.0, 12.0, 14.0])) error stop 2

    t = [(real(i), i = 1, 8)]
    t(2:8) = h1%p
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 3

    t = [(real(i), i = 1, 8)]
    h2%p = t(1:7)
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 4

    arr(1)%p => t(1:7)
    arr(2)%p => t(2:8)
    t = [(real(i), i = 1, 8)]
    arr(2)%p = arr(1)%p
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 5

    ! Pointer component section on RHS
    t = [(real(i), i = 1, 8)]
    h1%p => t
    t(2:8) = h1%p(1:7)
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 6

    ! Non-pointer array component section of a TARGET struct on RHS
    s%a = [(real(i), i = 1, 8)]
    p1 => s%a(2:8)
    p1 = s%a(1:7)
    if (any(s%a /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 7

    print *, "ok"
end program pointer_array_overlap_03
