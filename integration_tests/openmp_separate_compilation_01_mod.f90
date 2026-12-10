module openmp_separate_compilation_01_mod
    implicit none
contains
    subroutine dbl_omp_explicit(x)
        integer, intent(inout) :: x(4)
        integer :: i
        !$omp parallel do
        do i = 1, 4
            x(i) = 2 * x(i)
        end do
        !$omp end parallel do
    end subroutine dbl_omp_explicit

    subroutine dbl_omp_assumed(x)
        real, intent(inout) :: x(:)
        integer :: i
        !$omp parallel do
        do i = 1, size(x)
            x(i) = 2.0 * x(i)
        end do
        !$omp end parallel do
    end subroutine dbl_omp_assumed

    subroutine dbl_dc_assumed(x)
        real, intent(inout) :: x(:)
        integer :: i
        do concurrent (i = 1:size(x))
            x(i) = 2.0 * x(i)
        end do
    end subroutine dbl_dc_assumed
end module openmp_separate_compilation_01_mod
