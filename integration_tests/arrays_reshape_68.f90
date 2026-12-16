program arrays_reshape_68
    implicit none
    integer :: s(3), s2(5), m(2, 3)
    integer, allocatable :: sa(:), ba(:,:,:)
    integer :: a(6), a4(4), b(1, 2, 3), c(2, 3), d(3, 2)

    a = [1, 2, 3, 4, 5, 6]
    a4 = [1, 2, 3, 4]

    ! 1. Section with omitted lower bound: s(:3)
    s = [1, 2, 3]
    b = reshape(source=a, shape=s(:3))
    if (any(b /= reshape(a, [1, 2, 3]))) error stop 1

    ! 2. Section with non-1 lower bound: s2(2:4)
    s2 = [99, 1, 2, 3, 99]
    b = reshape(source=a, shape=s2(2:4))
    if (any(b /= reshape(a, [1, 2, 3]))) error stop 2

    ! 3. Section with positive non-unit stride: s2(1:5:2)
    s2 = [1, 99, 2, 99, 3]
    b = reshape(source=a, shape=s2(1:5:2))
    if (any(b /= reshape(a, [1, 2, 3]))) error stop 3

    ! 4. Section with negative stride: s2(5:1:-2)
    s2 = [3, 99, 2, 99, 1]
    b = reshape(source=a, shape=s2(5:1:-2))
    if (any(b /= reshape(a, [1, 2, 3]))) error stop 4

    ! 5. Section of an allocatable array with constant bounds: sa(1:3)
    allocate(sa(5))
    sa = [1, 2, 3, 99, 99]
    b = reshape(source=a, shape=sa(1:3))
    if (any(b /= reshape(a, [1, 2, 3]))) error stop 5

    ! 6. 1D section of a 2D array: m(2, :)
    m(1, :) = [99, 99, 99]
    m(2, :) = [1, 2, 3]
    b = reshape(source=a, shape=m(2, :))
    if (any(b /= reshape(a, [1, 2, 3]))) error stop 6

    ! 7. Array-section shape with pad=
    s2 = [2, 3, 99, 99, 99]
    c = reshape(a4, s2(1:2), pad=[7, 8])
    if (any(c /= reshape([1, 2, 3, 4, 7, 8], [2, 3]))) error stop 7

    ! 8. Array-section shape with order=
    s2 = [3, 2, 99, 99, 99]
    d = reshape(a, s2(1:2), order=[2, 1])
    if (any(d /= reshape(a, [3, 2], order=[2, 1]))) error stop 8

    ! 9. Allocatable target and passing reshape with section shape to a subroutine
    allocate(ba(1, 2, 3))
    ba = reshape(a, s(:3))
    if (any(ba /= reshape(a, [1, 2, 3]))) error stop 9
    call check_3d(reshape(a, s(:3)), reshape(a, [1, 2, 3]))

    print *, "ok"
contains
    subroutine check_3d(got, expected)
        integer, intent(in) :: got(:,:,:), expected(:,:,:)
        if (any(shape(got) /= shape(expected))) error stop 10
        if (any(got /= expected)) error stop 11
    end subroutine
end program
