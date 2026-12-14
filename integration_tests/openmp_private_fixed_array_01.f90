program openmp_private_fixed_array_01
    implicit none
    integer, parameter :: n = 10000
    real(8) :: rac(3), rab(3), rbc(3), mat(2, 2), dac, dbc, total
    integer :: i

    total = 0.0d0
!$omp parallel private(i, rac, rab, rbc, mat, dac, dbc) reduction(+:total)
!$omp do
    do i = 1, n
        rac = [1.0d0, 2.0d0, dble(mod(i, 7))]
        rab = [0.5d0, 1.5d0, 2.5d0]
        dac = sqrt(sum(rac * rac))
        rbc(:) = rac(:) - rab(:)
        dbc = sqrt(sum(rbc * rbc))
        mat(1, 1) = dac
        mat(2, 1) = dbc
        mat(1, 2) = 1.0d0
        mat(2, 2) = 2.0d0
        total = total + sum(mat)
    end do
!$omp end do
!$omp end parallel

    if (total <= 0.0d0) error stop 1
    print *, "ok"
end program
