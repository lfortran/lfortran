! An internal procedure used in a parallel region of a submodule, with the
! same name as those of openmp_131.f90 and openmp_131_g.f90, each compiled
! into its own object file.
submodule (openmp_131_m) openmp_131_s
    implicit none
contains
    module subroutine add_one(x)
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
            work = a + 1
        end function work
    end subroutine add_one
end submodule openmp_131_s
