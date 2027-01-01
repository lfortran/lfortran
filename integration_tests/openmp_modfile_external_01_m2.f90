module openmp_modfile_external_01_m2
    implicit none
contains
    subroutine compute_force(f)
        use openmp_modfile_external_01_m1, only: omp_enabled, n_threads, chunk_sz, u_eff, yn_periodic
        implicit none
        real(8), intent(out) :: f(3)
        integer :: i
        f = 0.0d0
        !$omp parallel default(none) private(i) shared(u_eff, yn_periodic, chunk_sz) &
        !$omp& reduction(+:f) if(omp_enabled) num_threads(n_threads)
        !$omp do schedule(static, chunk_sz)
        do i = 1, 5
            if (yn_periodic == 'y') then
                f(1) = f(1) + u_eff(i, 1, 1)
                f(2) = f(2) + 2.0d0
                f(3) = f(3) + real(i, 8)
            end if
        end do
        !$omp end do
        !$omp end parallel
    end subroutine
end module
