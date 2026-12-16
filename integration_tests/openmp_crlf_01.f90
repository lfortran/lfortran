! OpenMP directives in a file with CRLF line endings
! (this file must keep its CRLF line endings)
program openmp_crlf_01
    implicit none
    integer :: i, tmp
    integer :: a(8), b(8), c(8), d(8)

    a = 0
!$omp parallel do
    do i = 1, 8
        a(i) = i * 2
    end do
!$omp end parallel do
    if (any(a /= [2, 4, 6, 8, 10, 12, 14, 16])) error stop 1

    b = 0
!$omp parallel do private(tmp) shared(b)
    do i = 1, 8
        tmp = i * 3
        b(i) = tmp
    end do
!$omp end parallel do
    if (any(b /= [3, 6, 9, 12, 15, 18, 21, 24])) error stop 2

    c = 0
!$omp parallel &
!$omp& do private(tmp) &
!$omp& shared(c)
    do i = 1, 8
        tmp = i + 10
        c(i) = tmp
    end do
!$omp end parallel &
!$omp& do
    if (any(c /= [11, 12, 13, 14, 15, 16, 17, 18])) error stop 3

    d = 0
!$omp parallel
!$omp do
    do i = 1, 8
        d(i) = i * i
    end do
!$omp end do
!$omp end parallel
    if (any(d /= [1, 4, 9, 16, 25, 36, 49, 64])) error stop 4

!$omp	parallel	do
    do i = 1, 8
        a(i) = a(i) + 1
    end do
!$omp	end	parallel	do
    if (any(a /= [3, 5, 7, 9, 11, 13, 15, 17])) error stop 5

    print *, "ok"
end program openmp_crlf_01
