program intrinsics_523
    implicit none

    type :: holder
        real, pointer :: p(:) => null()
        real, pointer :: p2(:,:) => null()
    end type

    type :: outer_t
        type(holder) :: h
    end type

    type(holder) :: h
    type(holder) :: ha(2)
    type(outer_t) :: o
    real, target :: x(6)
    real, target :: m(4, 4)

    x = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    m = 1.0

    ! 1D strided vs contiguous pointer component
    h%p => x(1::2)
    if (is_contiguous(h%p)) error stop 1

    h%p => x
    if (.not. is_contiguous(h%p)) error stop 2

    h%p => x(2:5)
    if (.not. is_contiguous(h%p)) error stop 3

    ! 2D strided vs contiguous pointer component
    h%p2 => m(1::2, :)
    if (is_contiguous(h%p2)) error stop 4

    h%p2 => m(:, 1::2)
    if (is_contiguous(h%p2)) error stop 5

    h%p2 => m(:, 2:3)
    if (.not. is_contiguous(h%p2)) error stop 6

    h%p2 => m
    if (.not. is_contiguous(h%p2)) error stop 7

    ! Nested derived-type pointer component
    o%h%p => x(1::2)
    if (is_contiguous(o%h%p)) error stop 8

    o%h%p => x(2:5)
    if (.not. is_contiguous(o%h%p)) error stop 9

    ! Array of derived types with pointer component
    ha(2)%p => x(1::2)
    if (is_contiguous(ha(2)%p)) error stop 10

    ha(2)%p => x
    if (.not. is_contiguous(ha(2)%p)) error stop 11

    ! Dummy argument derived type with pointer component
    h%p => x(1::2)
    call check_dummy(h, .false.)
    h%p => x(2:5)
    call check_dummy(h, .true.)

contains

    subroutine check_dummy(arg, expected)
        type(holder), intent(in) :: arg
        logical, intent(in) :: expected
        if (is_contiguous(arg%p) .neqv. expected) error stop 12
    end subroutine

end program intrinsics_523
