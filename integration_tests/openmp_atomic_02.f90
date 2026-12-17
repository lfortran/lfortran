program openmp_atomic_02
    implicit none
    integer, parameter :: n = 1000, niter = 20000
    integer(4) :: isum4
    integer(8) :: isum8
    real(4) :: rsum4
    real(8) :: rsum8
    real(8), allocatable :: arr(:,:)
    integer :: i, a, b

    allocate(arr(3, n))
    arr = 0.0d0
    isum4 = 0
    isum8 = 0_8
    rsum4 = 0.0
    rsum8 = 0.0d0

!$omp parallel do private(i, a, b) shared(isum4, isum8, rsum4, rsum8, arr)
    do i = 1, niter
        a = mod(i * 7, n) + 1
        b = mod(i * 13 + 3, n) + 1
!$omp atomic
        isum4 = isum4 + 2
!$omp atomic
        isum4 = isum4 - 1
!$omp atomic
        isum8 = 1_8 + isum8
!$omp atomic
        rsum4 = rsum4 + 0.5
!$omp atomic
        rsum8 = rsum8 + 1.5d0
!$omp atomic
        arr(1, a) = arr(1, a) + 0.25d0
!$omp atomic
        arr(1, b) = arr(1, b) - 0.25d0
    end do
!$omp end parallel do

    if (isum4 /= niter) error stop 1
    if (isum8 /= int(niter, 8)) error stop 2
    if (abs(rsum4 - 0.5 * real(niter)) > 1.0e-2) error stop 3
    if (abs(rsum8 - 1.5d0 * dble(niter)) > 1.0d-6) error stop 4
    if (abs(sum(arr)) > 1.0d-6) error stop 5
    print *, "ok"
end program
