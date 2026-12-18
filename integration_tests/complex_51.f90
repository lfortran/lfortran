! The real and imaginary parts of an allocatable or pointer complex array
! component of a derived type, passed as whole arrays to explicit-shape and
! assumed-shape dummy arguments and to sum() (#19090).
program complex_51
    implicit none
    type :: t
        complex, allocatable :: z(:)
        complex(8), pointer :: w(:) => null()
    end type
    type(t) :: b
    integer :: i

    allocate(b%z(3))
    allocate(b%w(4))
    do i = 1, 3
        b%z(i) = cmplx(real(i), real(10*i))
    end do
    do i = 1, 4
        b%w(i) = cmplx(real(-i, 8), real(100*i, 8), kind=8)
    end do

    call explicit_shape(b%z%re, [1.0, 2.0, 3.0])
    call explicit_shape(b%z%im, [10.0, 20.0, 30.0])
    call assumed_shape(b%z%re, [1.0, 2.0, 3.0])
    call assumed_shape(b%z%im, [10.0, 20.0, 30.0])
    if (abs(sum(b%z%re) - 6.0) > 1e-5) error stop 1
    if (abs(sum(b%z%im) - 60.0) > 1e-5) error stop 2

    call explicit_shape_8(b%w%re, [-1.0d0, -2.0d0, -3.0d0, -4.0d0])
    call explicit_shape_8(b%w%im, [100.0d0, 200.0d0, 300.0d0, 400.0d0])
    call assumed_shape_8(b%w%re, [-1.0d0, -2.0d0, -3.0d0, -4.0d0])
    call assumed_shape_8(b%w%im, [100.0d0, 200.0d0, 300.0d0, 400.0d0])
    if (abs(sum(b%w%re) + 10.0d0) > 1d-12) error stop 3
    if (abs(sum(b%w%im) - 1000.0d0) > 1d-12) error stop 4

    deallocate(b%z, b%w)
    print *, "ok"

contains

    subroutine explicit_shape(x, expected)
        real, intent(in) :: x(3)
        real, intent(in) :: expected(3)
        if (any(abs(x - expected) > 1e-5)) error stop 10
    end subroutine

    subroutine assumed_shape(x, expected)
        real, intent(in) :: x(:)
        real, intent(in) :: expected(:)
        if (size(x) /= size(expected)) error stop 11
        if (any(abs(x - expected) > 1e-5)) error stop 12
    end subroutine

    subroutine explicit_shape_8(x, expected)
        real(8), intent(in) :: x(4)
        real(8), intent(in) :: expected(4)
        if (any(abs(x - expected) > 1d-12)) error stop 13
    end subroutine

    subroutine assumed_shape_8(x, expected)
        real(8), intent(in) :: x(:)
        real(8), intent(in) :: expected(:)
        if (size(x) /= size(expected)) error stop 14
        if (any(abs(x - expected) > 1d-12)) error stop 15
    end subroutine

end program complex_51
