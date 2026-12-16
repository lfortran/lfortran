module openmp_fast_alias_01_m
    implicit none

    type :: grid_t
        integer :: nx = 0
        integer :: ny = 0
        integer, allocatable :: colors(:, :)
        real(8), allocatable :: depth(:, :)
    end type grid_t

contains

    subroutine fill_column(self, col, scale)
        class(grid_t), intent(inout) :: self
        integer, intent(in) :: col
        real(8), intent(in) :: scale
        integer :: row
        do row = 1, self%ny
            self%colors(row, col) = row + 10 * col
            self%depth(row, col) = real(row + col, 8) * scale
        end do
    end subroutine fill_column

    subroutine parallel_render(self, scale, counter)
        class(grid_t), intent(inout) :: self
        real(8), intent(in) :: scale
        integer, intent(inout) :: counter
        integer :: col
        !$omp parallel do default(shared) private(col)
        do col = 1, self%nx
            call fill_column(self, col, scale)
            !$omp atomic
            counter = counter + 1
        end do
        !$omp end parallel do
    end subroutine parallel_render

    subroutine accumulate_shared(x)
        integer, intent(inout) :: x
        !$omp critical
        x = x + 1
        !$omp end critical
    end subroutine accumulate_shared

end module openmp_fast_alias_01_m

program openmp_fast_alias_01
    use openmp_fast_alias_01_m
    implicit none

    type(grid_t) :: g
    integer :: row, col, counter, shared_hits
    real(8) :: expected_depth

    g%nx = 32
    g%ny = 16
    allocate(g%colors(g%ny, g%nx))
    allocate(g%depth(g%ny, g%nx))
    g%colors = 0
    g%depth = 0.0d0

    counter = 0
    call parallel_render(g, 0.5d0, counter)
    if (counter /= g%nx) error stop

    do col = 1, g%nx
        do row = 1, g%ny
            if (g%colors(row, col) /= row + 10 * col) error stop
            expected_depth = real(row + col, 8) * 0.5d0
            if (abs(g%depth(row, col) - expected_depth) > 1.0d-12) error stop
        end do
    end do

    shared_hits = 0
    !$omp parallel shared(shared_hits)
    call accumulate_shared(shared_hits)
    !$omp end parallel
    if (shared_hits < 1) error stop
end program openmp_fast_alias_01
