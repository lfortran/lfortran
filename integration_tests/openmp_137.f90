program openmp_137
    implicit none
    integer :: a(4), b(4), i, master_count

    a = 0
    master_count = 0
!$omp parallel shared(a, master_count) private(i)
    if (.true.) then
!$omp master
        do i = 1, 4
!$omp critical
            a(i) = i
!$omp end critical
        end do
        master_count = master_count + 1
!$omp end master
    else
!$omp master
        if (.true.) then
!$omp critical
            a(1) = -1
!$omp end critical
        end if
!$omp end master
    end if
!$omp barrier
!$omp do
    do i = 1, 4
        a(i) = a(i) * 2
    end do
!$omp end do
!$omp end parallel
    if (master_count /= 1) error stop
    if (any(a /= [2, 4, 6, 8])) error stop

    b = 0
!$omp parallel shared(b) private(i)
    if (.true.) then
!$omp master
        do i = 1, 4
!$omp critical
            b(i) = i + 10
!$omp end critical
        end do
!$omp end master
    end if
!$omp barrier
!$omp do
    do i = 1, 4
        b(i) = b(i) * 3
    end do
!$omp end parallel
    if (any(b /= [33, 36, 39, 42])) error stop

    print *, a, b, master_count
end program openmp_137
