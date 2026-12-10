module openmp_138_mod
    implicit none
contains
    subroutine fill_default(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
!$omp do
        do i = 1, n
            a(i) = i * 2
        end do
!$omp end do
    end subroutine fill_default

    subroutine fill_scheduled(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
!$omp do schedule(dynamic, 2)
        do i = 1, n
            a(i) = i * 3
        end do
!$omp end do
    end subroutine fill_scheduled

    subroutine sum_reduction(a, n, total)
        integer, intent(in) :: n
        integer, intent(in) :: a(n)
        integer, intent(inout) :: total
        integer :: i
!$omp do reduction(+:total)
        do i = 1, n
            total = total + a(i)
        end do
!$omp end do
    end subroutine sum_reduction

    subroutine run_sections(x, y)
        integer, intent(inout) :: x, y
!$omp sections
!$omp section
        x = 11
!$omp section
        y = 22
!$omp end sections
    end subroutine run_sections
end module openmp_138_mod

program openmp_138
    use openmp_138_mod
    implicit none
    integer, parameter :: n = 16
    integer :: a(n), b(n), total, x, y, i

    a = 0
    call fill_default(a, n)
    do i = 1, n
        if (a(i) /= i * 2) error stop 1
    end do

    a = 0
    b = 0
!$omp parallel shared(a, b)
    call fill_default(a, n)
    call fill_scheduled(b, n)
!$omp end parallel
    do i = 1, n
        if (a(i) /= i * 2) error stop 2
        if (b(i) /= i * 3) error stop 3
    end do

    total = 0
!$omp parallel shared(a, total)
    call sum_reduction(a, n, total)
!$omp end parallel
    if (total /= n * (n + 1)) error stop 4

    x = 0
    y = 0
!$omp parallel shared(x, y)
    call run_sections(x, y)
!$omp end parallel
    if (x /= 11 .or. y /= 22) error stop 5

    print *, total, x, y
end program openmp_138
