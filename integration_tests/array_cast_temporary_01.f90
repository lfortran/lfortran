! A real elemental intrinsic of an array assigned to a complex pointer array
! is converted to complex and evaluated into a temporary, because the
! pointer may alias the argument. The temporary takes the shape of the
! array argument (#18676, #19477). The same holds for the negation of a
! logical elemental intrinsic.
program array_cast_temporary_01
    implicit none
    type :: fvec
        complex(8), pointer :: data(:)
    end type
    type(fvec) :: x, z
    complex(8), pointer :: p(:), w(:)
    logical, pointer :: l(:), m(:)
    integer :: n(3)

    ! Pointer components (#19477)
    allocate(x%data(2), z%data(2))
    x%data = [(3d0, 4d0), (0d0, -2d0)]
    z%data = abs(x%data)
    if (any(z%data /= [(5d0, 0d0), (2d0, 0d0)])) error stop 1
    z%data = real(x%data, kind=8)
    if (any(z%data /= [(3d0, 0d0), (0d0, 0d0)])) error stop 2

    ! A pointer array assigned from itself (#18676)
    allocate(p(3))
    p = [(1.5d0, 2.5d0), (2.5d0, 1d0), (-3.5d0, 0d0)]
    p = real(p, kind=8)
    if (any(p /= [(1.5d0, 0d0), (2.5d0, 0d0), (-3.5d0, 0d0)])) error stop 3

    ! Through another pointer to the same target
    w => p
    p = abs(w)
    if (any(p /= [(1.5d0, 0d0), (2.5d0, 0d0), (3.5d0, 0d0)])) error stop 4

    ! A reversed section of the target
    p = [(1.5d0, 2.5d0), (2.5d0, 1d0), (3.5d0, 0d0)]
    p = real(w(3:1:-1), kind=8)
    if (any(p /= [(3.5d0, 0d0), (2.5d0, 0d0), (1.5d0, 0d0)])) error stop 5

    ! An integer elemental intrinsic converted to complex
    p = [(1.4d0, 0d0), (2.6d0, 0d0), (-3.5d0, 0d0)]
    n = nint(real(w))
    p = nint(real(w(3:1:-1)))
    if (any(n /= [1, 3, -4])) error stop 6
    if (any(p /= [(-4d0, 0d0), (3d0, 0d0), (1d0, 0d0)])) error stop 7

    ! The negation of a logical elemental intrinsic
    allocate(l(3))
    l = [.true., .false., .true.]
    m => l
    l = .not. logical(m, kind=4)
    if (any(l .neqv. [.false., .true., .false.])) error stop 8
    l = .not. logical(m(3:1:-1))
    if (any(l .neqv. [.true., .false., .true.])) error stop 9

    deallocate(x%data, z%data, p, l)
    print *, "ok"
end program
