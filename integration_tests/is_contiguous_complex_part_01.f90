program is_contiguous_complex_part_01
    ! The real and imaginary parts of a complex array with more than one
    ! element are stride-2 views, so they are not contiguous.
    implicit none
    complex :: z(4)
    complex(8) :: w(3, 2)
    complex, allocatable :: za(:)

    z = (1.0, 2.0)
    if (is_contiguous(z%re)) error stop 1
    if (is_contiguous(z%im)) error stop 2
    if (.not. is_contiguous(z)) error stop 3

    w = (3.0d0, 4.0d0)
    if (is_contiguous(w%re)) error stop 4
    if (is_contiguous(w%im)) error stop 5
    if (is_contiguous(w(:, 1)%re)) error stop 6

    allocate(za(5))
    za = (5.0, 6.0)
    if (is_contiguous(za%re)) error stop 7
    if (is_contiguous(za%im)) error stop 8
    if (is_contiguous(za(2:4)%im)) error stop 9

    call check(z)
    call check(za)

    if (any(z%re /= 1.0) .or. any(z%im /= 2.0)) error stop 10
    print *, is_contiguous(z%re), is_contiguous(z%im)
contains
    subroutine check(a)
        complex, intent(in) :: a(:)
        if (is_contiguous(a%re)) error stop 11
        if (is_contiguous(a%im)) error stop 12
    end subroutine
end program
