subroutine openmp_131_triple(x)
    implicit none
    real, intent(inout) :: x(100)
    integer :: i
    !$omp parallel do
    do i = 1, size(x)
        x(i) = work(x(i))
    end do
    !$omp end parallel do
contains
    real function work(a)
        real, intent(in) :: a
        work = 3*a
    end function work
end subroutine openmp_131_triple
