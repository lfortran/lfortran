module openmp_modfile_external_01_m1
    implicit none
    logical :: omp_enabled = .true.
    integer :: n_threads = 2
    integer :: chunk_sz = 2
    real(8), allocatable :: u_eff(:, :, :)
    character(1) :: yn_periodic = 'y'
end module
