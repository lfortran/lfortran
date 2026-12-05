program array_flat_fill_02
    implicit none

    type :: holder_t
        real(8), pointer :: arr(:,:) => null()
    end type

    real(8), pointer :: p2(:,:), p3(:,:,:), p4(:,:,:,:)
    real(8), target :: base2(6, 6), base3(4, 4, 4)
    type(holder_t) :: h
    integer :: i, j, k

    ! Contiguous 2D, 3D, 4D POINTER arrays: non-zero and zero fills
    allocate(p2(4, 5))
    p2 = 3.5d0
    if (any(p2 /= 3.5d0)) error stop
    p2 = 0.0d0
    if (any(p2 /= 0.0d0)) error stop

    allocate(p3(2, 3, 4))
    p3 = -1.25d0
    if (any(p3 /= -1.25d0)) error stop
    p3 = 0.0d0
    if (any(p3 /= 0.0d0)) error stop

    allocate(p4(2, 3, 2, 4))
    p4 = 7.5d0
    if (any(p4 /= 7.5d0)) error stop
    p4 = 0.0d0
    if (any(p4 /= 0.0d0)) error stop

    ! Non-default lower bounds on POINTER array
    deallocate(p2)
    allocate(p2(-1:2, 0:3))
    p2 = 3.5d0
    do j = 0, 3
        do i = -1, 2
            if (p2(i, j) /= 3.5d0) error stop
        end do
    end do
    p2 = 0.0d0
    if (any(p2 /= 0.0d0)) error stop

    ! Empty (size == 0) POINTER arrays
    deallocate(p2, p3, p4)
    allocate(p2(0, 5))
    p2 = 3.5d0
    p2 = 0.0d0
    if (size(p2) /= 0) error stop

    allocate(p3(2, 0, 4))
    p3 = 3.5d0
    p3 = 0.0d0
    if (size(p3) /= 0) error stop

    allocate(p4(2, 3, 0, 4))
    p4 = 3.5d0
    p4 = 0.0d0
    if (size(p4) /= 0) error stop
    deallocate(p2, p3, p4)

    ! Non-contiguous strided 2D POINTER array: only pointed-to elements change
    base2 = 9.0d0
    p2 => base2(1:6:2, 1:6:2)
    p2 = 0.0d0
    do j = 1, 6
        do i = 1, 6
            if (mod(i, 2) == 1 .and. mod(j, 2) == 1) then
                if (base2(i, j) /= 0.0d0) error stop
            else
                if (base2(i, j) /= 9.0d0) error stop
            end if
        end do
    end do

    p2 = 3.5d0
    do j = 1, 6
        do i = 1, 6
            if (mod(i, 2) == 1 .and. mod(j, 2) == 1) then
                if (base2(i, j) /= 3.5d0) error stop
            else
                if (base2(i, j) /= 9.0d0) error stop
            end if
        end do
    end do

    ! Non-contiguous strided 3D POINTER array
    base3 = 5.0d0
    p3 => base3(1:4:2, 1:4:2, 1:4:2)
    p3 = 0.0d0
    do k = 1, 4
        do j = 1, 4
            do i = 1, 4
                if (mod(i, 2) == 1 .and. mod(j, 2) == 1 .and. mod(k, 2) == 1) then
                    if (base3(i, j, k) /= 0.0d0) error stop
                else
                    if (base3(i, j, k) /= 5.0d0) error stop
                end if
            end do
        end do
    end do

    ! Derived-type pointer component: contiguous and non-contiguous
    base2 = 4.0d0
    h%arr => base2
    h%arr = 0.0d0
    if (any(base2 /= 0.0d0)) error stop

    base2 = 8.0d0
    h%arr => base2(1:6:2, 1:6:2)
    h%arr = 0.0d0
    do j = 1, 6
        do i = 1, 6
            if (mod(i, 2) == 1 .and. mod(j, 2) == 1) then
                if (base2(i, j) /= 0.0d0) error stop
            else
                if (base2(i, j) /= 8.0d0) error stop
            end if
        end do
    end do

    ! Non-CONTIGUOUS assumed-shape dummy: contiguous actual and strided slice
    base2 = 12.0d0
    call fill_assumed(base2, 2.5d0)
    if (any(base2 /= 2.5d0)) error stop
    call fill_assumed(base2, 0.0d0)
    if (any(base2 /= 0.0d0)) error stop

    base2 = 12.0d0
    call fill_assumed(base2(::2, ::2), 0.0d0)
    do j = 1, 6
        do i = 1, 6
            if (mod(i, 2) == 1 .and. mod(j, 2) == 1) then
                if (base2(i, j) /= 0.0d0) error stop
            else
                if (base2(i, j) /= 12.0d0) error stop
            end if
        end do
    end do

    call fill_assumed(base2(::2, ::2), 3.5d0)
    do j = 1, 6
        do i = 1, 6
            if (mod(i, 2) == 1 .and. mod(j, 2) == 1) then
                if (base2(i, j) /= 3.5d0) error stop
            else
                if (base2(i, j) /= 12.0d0) error stop
            end if
        end do
    end do

    print *, "ok"
contains

    subroutine fill_assumed(x, val)
        real(8), intent(inout) :: x(:,:)
        real(8), intent(in) :: val
        x = val
    end subroutine

end program
