module reshape_runtime_01_mod
    implicit none

    type :: pod_t
        integer :: a
        real(8) :: b
    end type

    type :: alloc_t
        integer :: id
        integer, allocatable :: vals(:)
    end type

contains

    subroutine reshape_1d_to_2d(n, m, v, x)
        integer, intent(in) :: n, m
        real(8), intent(in) :: v(n*m)
        real(8), intent(out) :: x(n, m)
        x = reshape(v, [n, m])
    end subroutine

    subroutine reshape_2d_to_1d(n, m, x, v)
        integer, intent(in) :: n, m
        real(8), intent(in) :: x(n, m)
        real(8), intent(out) :: v(n*m)
        v = reshape(x, [n*m])
    end subroutine

    subroutine reshape_2d_to_3d(n1, n2, n3, src, dst)
        integer, intent(in) :: n1, n2, n3
        integer, intent(in) :: src(n1*n2, n3)
        integer, intent(out) :: dst(n1, n2, n3)
        dst = reshape(src, [n1, n2, n3])
    end subroutine

    subroutine reshape_assumed_1d(n, m, v, x)
        integer, intent(in) :: n, m
        real(8), intent(in) :: v(:)
        real(8), intent(out) :: x(n, m)
        x = reshape(v, [n, m])
    end subroutine

    subroutine reshape_assumed_2d(n, m, a, x)
        integer, intent(in) :: n, m
        real(8), intent(in) :: a(:,:)
        real(8), intent(out) :: x(n, m)
        x = reshape(a, [n, m])
    end subroutine

    subroutine reshape_with_pad(n, m, v, p, x)
        integer, intent(in) :: n, m
        integer, intent(in) :: v(:), p(:)
        integer, intent(out) :: x(n, m)
        x = reshape(v, [n, m], pad=p)
    end subroutine

    subroutine reshape_with_order(n, m, v, x)
        integer, intent(in) :: n, m
        integer, intent(in) :: v(n*m)
        integer, intent(out) :: x(n, m)
        x = reshape(v, [n, m], order=[2, 1])
    end subroutine

end module

program reshape_runtime_01
    use reshape_runtime_01_mod
    implicit none

    integer :: i, j, k, n, m, n1, n2, n3
    real(8), allocatable :: v(:), x(:,:), y(:,:), big(:), z(:,:)
    integer, allocatable :: iv2(:,:), iv3(:,:,:), iv1(:), ix2(:,:)
    character(len=4), allocatable :: csrc(:), cdst(:,:)
    type(pod_t), allocatable :: psrc(:), pdst(:,:)
    type(alloc_t), allocatable :: asrc(:), adst(:,:)

    ! 1. Contiguous 1D -> 2D and 2D -> 1D with runtime shape
    n = 3
    m = 4
    allocate(v(n*m), x(n, m))
    do i = 1, n*m
        v(i) = real(i, 8)
    end do
    call reshape_1d_to_2d(n, m, v, x)
    do j = 1, m
        do i = 1, n
            if (x(i, j) /= real(i + (j - 1) * n, 8)) error stop 1
        end do
    end do

    v = 0.0d0
    call reshape_2d_to_1d(n, m, x, v)
    do i = 1, n*m
        if (v(i) /= real(i, 8)) error stop 2
    end do

    ! 2. Contiguous 2D -> 3D
    n1 = 2; n2 = 3; n3 = 4
    allocate(iv2(n1*n2, n3), iv3(n1, n2, n3))
    k = 0
    do j = 1, n3
        do i = 1, n1*n2
            k = k + 1
            iv2(i, j) = k
        end do
    end do
    call reshape_2d_to_3d(n1, n2, n3, iv2, iv3)
    k = 0
    do j = 1, n3
        do m = 1, n2
            do i = 1, n1
                k = k + 1
                if (iv3(i, m, j) /= k) error stop 3
            end do
        end do
    end do

    ! 3. Contiguous slice with non-zero offset (1D and 2D)
    n = 2; m = 3
    allocate(big(20), y(n, m))
    do i = 1, 20
        big(i) = real(i * 10, 8)
    end do
    y = reshape(big(5:10), [n, m])
    do j = 1, m
        do i = 1, n
            if (y(i, j) /= real((4 + i + (j - 1) * n) * 10, 8)) error stop 4
        end do
    end do

    ! Contiguous 2D slice (columns 2..4 of 3x4)
    y = reshape(x(:, 2:3), [2, 3])
    if (y(1,1) /= 4.0d0 .or. y(2,1) /= 5.0d0 .or. y(1,2) /= 6.0d0 .or. &
        y(2,2) /= 7.0d0 .or. y(1,3) /= 8.0d0 .or. y(2,3) /= 9.0d0) error stop 5

    ! 4. Assumed-shape dummy: contiguous actual AND strided actual AND reversed actual
    call reshape_assumed_1d(2, 3, big(1:6), y)
    do j = 1, 3
        do i = 1, 2
            if (y(i, j) /= real((i + (j - 1) * 2) * 10, 8)) error stop 6
        end do
    end do

    ! Non-contiguous strided slice via assumed-shape dummy
    call reshape_assumed_1d(2, 3, big(1:11:2), y)
    if (y(1,1) /= 10.0d0 .or. y(2,1) /= 30.0d0 .or. y(1,2) /= 50.0d0 .or. &
        y(2,2) /= 70.0d0 .or. y(1,3) /= 90.0d0 .or. y(2,3) /= 110.0d0) error stop 7

    ! Reversed strided slice via assumed-shape dummy
    call reshape_assumed_1d(2, 3, big(6:1:-1), y)
    if (y(1,1) /= 60.0d0 .or. y(2,1) /= 50.0d0 .or. y(1,2) /= 40.0d0 .or. &
        y(2,2) /= 30.0d0 .or. y(1,3) /= 20.0d0 .or. y(2,3) /= 10.0d0) error stop 8

    ! Direct strided slice in reshape
    y = reshape(big(2:12:2), [n, m])
    if (y(1,1) /= 20.0d0 .or. y(2,1) /= 40.0d0 .or. y(1,2) /= 60.0d0 .or. &
        y(2,2) /= 80.0d0 .or. y(1,3) /= 100.0d0 .or. y(2,3) /= 120.0d0) error stop 9

    ! 2D non-contiguous slice (every other row)
    call reshape_assumed_2d(2, 2, x(1:3:2, 1:2), y(1:2, 1:2))
    if (y(1,1) /= 1.0d0 .or. y(2,1) /= 3.0d0 .or. &
        y(1,2) /= 4.0d0 .or. y(2,2) /= 6.0d0) error stop 10

    ! 5. Source larger than target
    y = reshape(big, [n, m])
    do j = 1, m
        do i = 1, n
            if (y(i, j) /= real((i + (j - 1) * n) * 10, 8)) error stop 11
        end do
    end do

    ! 6. pad= with runtime shape
    n = 2; m = 3
    allocate(iv1(4), ix2(n, m))
    iv1 = [1, 2, 3, 4]
    call reshape_with_pad(n, m, iv1, [99, 100], ix2)
    if (ix2(1,1) /= 1 .or. ix2(2,1) /= 2 .or. ix2(1,2) /= 3 .or. &
        ix2(2,2) /= 4 .or. ix2(1,3) /= 99 .or. ix2(2,3) /= 100) error stop 12

    ! 7. order= with runtime shape
    deallocate(iv1)
    allocate(iv1(6))
    iv1 = [1, 2, 3, 4, 5, 6]
    call reshape_with_order(n, m, iv1, ix2)
    ! order=[2,1] fills rows first: row 1 is 1,2,3; row 2 is 4,5,6
    if (ix2(1,1) /= 1 .or. ix2(1,2) /= 2 .or. ix2(1,3) /= 3 .or. &
        ix2(2,1) /= 4 .or. ix2(2,2) /= 5 .or. ix2(2,3) /= 6) error stop 13

    ! 8. Zero-sized arrays
    n = 0; m = 3
    allocate(z(n, m))
    z = reshape(big(1:0), [n, m])
    if (size(z) /= 0 .or. size(z, 1) /= 0 .or. size(z, 2) /= 3) error stop 14
    deallocate(z)

    n = 3; m = 0
    allocate(z(n, m))
    z = reshape(big(1:0), [n, m])
    if (size(z) /= 0 .or. size(z, 1) /= 3 .or. size(z, 2) /= 0) error stop 15
    deallocate(z)

    ! 9. Self-reshape a = reshape(a, [m, n])
    n = 3; m = 4
    x = reshape(x, [m, n])
    if (size(x, 1) /= m .or. size(x, 2) /= n) error stop 16
    do j = 1, n
        do i = 1, m
            if (x(i, j) /= real(i + (j - 1) * m, 8)) error stop 17
        end do
    end do

    ! 10. Character array with runtime shape
    n = 2; m = 2
    allocate(csrc(4), cdst(n, m))
    csrc = ["aaaa", "bbbb", "cccc", "dddd"]
    cdst = reshape(csrc, [n, m])
    if (cdst(1,1) /= "aaaa" .or. cdst(2,1) /= "bbbb" .or. &
        cdst(1,2) /= "cccc" .or. cdst(2,2) /= "dddd") error stop 18

    ! 11. Derived-type arrays (POD and with allocatable components)
    allocate(psrc(4), pdst(n, m))
    do i = 1, 4
        psrc(i) = pod_t(i, real(i * 2, 8))
    end do
    pdst = reshape(psrc, [n, m])
    if (pdst(1,1)%a /= 1 .or. pdst(2,1)%a /= 2 .or. &
        pdst(1,2)%a /= 3 .or. pdst(2,2)%a /= 4) error stop 19
    if (pdst(2,2)%b /= 8.0d0) error stop 20

    allocate(asrc(4), adst(n, m))
    do i = 1, 4
        asrc(i)%id = i
        allocate(asrc(i)%vals(2))
        asrc(i)%vals = [i, i * 10]
    end do
    adst = reshape(asrc, [n, m])
    ! Mutate source after reshape to ensure deep copy (no shared allocatable buffer)
    asrc(1)%vals(1) = -999
    if (adst(1,1)%id /= 1 .or. adst(1,1)%vals(1) /= 1 .or. adst(1,1)%vals(2) /= 10) error stop 21
    if (adst(2,2)%id /= 4 .or. adst(2,2)%vals(1) /= 4 .or. adst(2,2)%vals(2) /= 40) error stop 22

    print *, "OK"
end program
