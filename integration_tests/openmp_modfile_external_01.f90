program openmp_modfile_external_01
    use openmp_modfile_external_01_m1, only: omp_enabled, u_eff, yn_periodic
    use openmp_modfile_external_01_m2, only: compute_force
    implicit none
    real(8) :: f(3)
    integer :: i

    allocate(u_eff(5, 1, 1))
    do i = 1, 5
        u_eff(i, 1, 1) = real(i, 8) * 10.0d0
    end do

    omp_enabled = .true.
    yn_periodic = 'y'
    call compute_force(f)
    if (abs(f(1) - 150.0d0) > 1.0d-12) error stop 1
    if (abs(f(2) - 10.0d0) > 1.0d-12) error stop 2
    if (abs(f(3) - 15.0d0) > 1.0d-12) error stop 3

    omp_enabled = .false.
    yn_periodic = 'y'
    call compute_force(f)
    if (abs(f(1) - 150.0d0) > 1.0d-12) error stop 4
    if (abs(f(2) - 10.0d0) > 1.0d-12) error stop 5
    if (abs(f(3) - 15.0d0) > 1.0d-12) error stop 6

    yn_periodic = 'n'
    call compute_force(f)
    if (abs(f(1)) > 1.0d-12) error stop 7
    if (abs(f(2)) > 1.0d-12) error stop 8
    if (abs(f(3)) > 1.0d-12) error stop 9

    deallocate(u_eff)
    print *, "ok"
end program
