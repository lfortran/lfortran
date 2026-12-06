program array_flat_fill_01
    implicit none

    real(8), allocatable :: a2(:,:), a3(:,:,:), a4(:,:,:,:)
    real(8) :: f2(3, 4), f3(2, 3, 4), f4(2, 2, 3, 2)
    integer, allocatable :: i3(:,:,:)
    logical, allocatable :: l2(:,:)
    complex(8), allocatable :: z2(:,:)
    integer :: i, j, k, l

    ! 2D, 3D, 4D allocatable zero-fills and non-zero fills
    allocate(a2(4, 5))
    a2 = 1.5d0
    if (any(a2 /= 1.5d0)) error stop
    a2 = 0.0d0
    if (any(a2 /= 0.0d0)) error stop

    allocate(a3(3, 4, 5))
    a3 = -2.25d0
    if (any(a3 /= -2.25d0)) error stop
    a3 = 0.0d0
    if (any(a3 /= 0.0d0)) error stop

    allocate(a4(2, 3, 2, 4))
    a4 = 7.0d0
    if (any(a4 /= 7.0d0)) error stop
    a4 = 0.0d0
    if (any(a4 /= 0.0d0)) error stop

    ! Non-default lower bounds on allocatable
    deallocate(a3)
    allocate(a3(-1:2, 0:3, 2:4))
    a3 = 3.5d0
    do k = 2, 4
        do j = 0, 3
            do i = -1, 2
                if (a3(i, j, k) /= 3.5d0) error stop
            end do
        end do
    end do
    a3 = 0.0d0
    if (any(a3 /= 0.0d0)) error stop

    ! Empty (size == 0) allocatable arrays
    deallocate(a2, a3, a4)
    allocate(a2(0, 5))
    a2 = 1.0d0
    a2 = 0.0d0
    if (size(a2) /= 0) error stop

    allocate(a3(3, 0, 5))
    a3 = 2.0d0
    a3 = 0.0d0
    if (size(a3) /= 0) error stop

    allocate(a4(2, 3, 0, 4))
    a4 = 3.0d0
    a4 = 0.0d0
    if (size(a4) /= 0) error stop

    ! Fixed-size 2D, 3D, 4D arrays
    f2 = 4.0d0
    if (any(f2 /= 4.0d0)) error stop
    f2 = 0.0d0
    if (any(f2 /= 0.0d0)) error stop

    f3 = -5.5d0
    if (any(f3 /= -5.5d0)) error stop
    f3 = 0.0d0
    if (any(f3 /= 0.0d0)) error stop

    f4 = 9.25d0
    do l = 1, 2
        do k = 1, 3
            do j = 1, 2
                do i = 1, 2
                    if (f4(i, j, k, l) /= 9.25d0) error stop
                end do
            end do
        end do
    end do
    f4 = 0.0d0
    if (any(f4 /= 0.0d0)) error stop

    ! Integer, logical, and complex arrays
    allocate(i3(2, 3, 4))
    i3 = 42
    if (any(i3 /= 42)) error stop
    i3 = 0
    if (any(i3 /= 0)) error stop

    allocate(l2(3, 4))
    l2 = .true.
    if (.not. all(l2)) error stop
    l2 = .false.
    if (any(l2)) error stop

    allocate(z2(2, 3))
    z2 = (1.0d0, -2.0d0)
    if (any(z2 /= (1.0d0, -2.0d0))) error stop
    z2 = (0.0d0, 0.0d0)
    if (any(z2 /= (0.0d0, 0.0d0))) error stop

    ! Explicit-shape dummy (PointerArray) fills including empty
    call fill_explicit(f3, 2, 3, 4, 11.0d0)
    if (any(f3 /= 11.0d0)) error stop
    call fill_explicit(f3, 2, 3, 4, 0.0d0)
    if (any(f3 /= 0.0d0)) error stop

    call fill_explicit_empty(0, 3)

    print *, "ok"
contains

    subroutine fill_explicit(x, n1, n2, n3, val)
        integer, intent(in) :: n1, n2, n3
        real(8), intent(inout) :: x(n1, n2, n3)
        real(8), intent(in) :: val
        x = val
    end subroutine

    subroutine fill_explicit_empty(n1, n2)
        integer, intent(in) :: n1, n2
        real(8) :: buf(n1, n2)
        buf = 1.0d0
        buf = 0.0d0
        if (size(buf) /= 0) error stop
    end subroutine

end program
