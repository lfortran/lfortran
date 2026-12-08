! Internal procedures of the same name used in parallel regions of a
! program, a submodule and a global procedure in separate object files.
program openmp_131
    use openmp_131_m, only: add_one
    implicit none
    interface
        subroutine openmp_131_triple(x)
            real, intent(inout) :: x(100)
        end subroutine openmp_131_triple
    end interface
    real :: x(100)
    integer :: i
    x = 1
    !$omp parallel do
    do i = 1, size(x)
        x(i) = work(x(i))
    end do
    !$omp end parallel do
    call add_one(x)
    call openmp_131_triple(x)
    print *, sum(x)
    if (any(abs(x - 9) > 1e-6)) error stop
contains
    real function work(a)
        real, intent(in) :: a
        work = 2*a
    end function work
end program openmp_131
