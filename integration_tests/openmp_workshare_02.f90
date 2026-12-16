program openmp_workshare_02
    implicit none
    type :: pw_t
        real(8), contiguous, pointer :: arr1d(:) => null()
        real(8), contiguous, pointer :: arr3d(:,:,:) => null()
    end type

    type(pw_t) :: pw1, pw2
    real(8) :: alpha
    integer :: i, j, k

    allocate(pw1%arr1d(-2:97), pw2%arr1d(1:100))
    allocate(pw1%arr3d(0:3, 1:4, -1:2), pw2%arr3d(1:4, 1:4, 1:4))

    do i = -2, 97
        pw1%arr1d(i) = dble(i + 3)
    end do
    pw2%arr1d = 10.0d0
    alpha = 2.5d0

!$omp parallel workshare default(none) shared(pw1, pw2, alpha)
    pw2%arr1d = pw2%arr1d + alpha * pw1%arr1d
!$omp end parallel workshare

    do i = 1, 100
        if (abs(pw2%arr1d(i) - (10.0d0 + 2.5d0 * dble(i))) > 1.0d-12) error stop 1
    end do

!$omp parallel workshare default(none) shared(pw1, pw2)
    pw2%arr1d(1:50) = pw1%arr1d(-2:47)
!$omp end parallel workshare

    do i = 1, 50
        if (abs(pw2%arr1d(i) - dble(i)) > 1.0d-12) error stop 2
    end do

    do k = -1, 2
        do j = 1, 4
            do i = 0, 3
                pw1%arr3d(i, j, k) = dble(i + 10*j + 100*(k + 2))
            end do
        end do
    end do
    pw2%arr3d = 0.0d0

!$omp parallel workshare default(none) shared(pw1, pw2)
    pw2%arr3d(:, :, :) = pw1%arr3d(:, :, :)
!$omp end parallel workshare

    do k = 1, 4
        do j = 1, 4
            do i = 1, 4
                if (abs(pw2%arr3d(i, j, k) - dble((i-1) + 10*j + 100*k)) > 1.0d-12) error stop 3
            end do
        end do
    end do

    deallocate(pw1%arr1d, pw2%arr1d, pw1%arr3d, pw2%arr3d)
    print *, "ok"
end program
