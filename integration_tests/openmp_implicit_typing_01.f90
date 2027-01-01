module openmp_implicit_typing_01_mod
contains
    subroutine test_custom_implicit(res_d, res_m, res_l)
        implicit double precision (a-h, o-z)
        implicit integer(8) (i-k, m-n)
        implicit logical (l)
        real(8), intent(out) :: res_d
        integer(8), intent(out) :: res_m
        logical, intent(out) :: res_l

        res_d = 0.0d0
        res_m = 0_8
!$omp parallel num_threads(2) private(d, m) reduction(+:res_d, res_m)
        d = 1.25d0
        m = 10000000000_8
        if (kind(d) /= 8) error stop "expected real(8) for d"
        if (kind(m) /= 8) error stop "expected integer(8) for m"
        res_d = res_d + d
        res_m = res_m + m
!$omp end parallel

!$omp parallel num_threads(1) shared(lflag)
        lflag = .true.
!$omp end parallel
        res_l = lflag
    end subroutine

    subroutine test_lastprivate(res_k)
        integer, intent(out) :: res_k
!$omp parallel do num_threads(2) lastprivate(klast) private(xtmp)
        do j = 1, 10
            xtmp = real(j)
            klast = int(xtmp) * 3
        end do
!$omp end parallel do
        res_k = klast
    end subroutine
end module

program openmp_implicit_typing_01
    use openmp_implicit_typing_01_mod
    integer :: n
    real(8) :: rd
    integer(8) :: rm
    logical :: rl
    integer :: rk

    ! Implicitly typed integer first appearing in private()
    n = 0
!$omp parallel num_threads(2) private(i) reduction(+:n)
    i = 1
    n = n + i
!$omp end parallel
    if (n /= 2) error stop "wrong sum for private(i)"

    ! Default implicit real and uppercase identifier in private()
    n = 0
!$omp parallel num_threads(2) private(X, K) reduction(+:n)
    x = 2.0
    k = int(x)
    n = n + k
!$omp end parallel
    if (n /= 4) error stop "wrong sum for private(X, K)"

    ! Implicitly typed variable first appearing in shared()
!$omp parallel num_threads(1) shared(sval)
    sval = 3.5
!$omp end parallel
    if (abs(sval - 3.5) > 1.0e-6) error stop "wrong shared(sval)"

    ! Implicitly typed variable first appearing in flush()
!$omp flush(fvar)
    fvar = 4.25
    if (abs(fvar - 4.25) > 1.0e-6) error stop "wrong flush(fvar)"

    ! Custom implicit rules in a module subroutine
    call test_custom_implicit(rd, rm, rl)
    if (abs(rd - 2.5d0) > 1.0d-12) error stop "wrong custom implicit real(8)"
    if (rm /= 20000000000_8) error stop "wrong custom implicit integer(8)"
    if (.not. rl) error stop "wrong custom implicit logical"

    ! Implicitly typed variable first appearing in lastprivate()
    call test_lastprivate(rk)
    if (rk /= 30) error stop "wrong lastprivate(klast)"

    ! Implicitly typed variable inside an internal procedure
    call internal_check()

    print *, "ok"
contains
    subroutine internal_check()
        integer :: s
        s = 0
!$omp parallel num_threads(2) private(m) reduction(+:s)
        m = 5
        s = s + m
!$omp end parallel
        if (s /= 10) error stop "wrong internal_check sum"
    end subroutine
end program
