module openmp_default_private_01_mod
    implicit none
    integer :: mod_t = 77
    integer, parameter :: mod_scale = 3
contains
    subroutine fill_assumed_size(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(*)
        integer :: i, tmp
        tmp = -99
        !$omp parallel do default(private) shared(n)
        do i = 1, n
            tmp = i * mod_scale
            a(i) = tmp
        end do
        !$omp end parallel do
        !$ if (tmp /= -99) error stop 10
    end subroutine
end module

program openmp_default_private_01
    use openmp_default_private_01_mod, only: mod_t, mod_scale, fill_assumed_size
    implicit none
    integer, parameter :: n = 100
    integer :: i, t, k, s, s1, s2, last_val, nt
    integer :: x(n), buf(4), a(10)
    real(8) :: rt, rx(n)
    logical :: run_par

    ! 1. Basic parallel do default(private) shared(x) with integer and real(8)
    t = 42
    rt = 3.5d0
    x = 0
    rx = 0.0d0
    !$omp parallel do default(private) shared(x, rx)
    do i = 1, n
        t = 2 * i
        x(i) = t + 1
        rt = dble(2 * i)
        rx(i) = rt + 1.0d0
    end do
    !$omp end parallel do
    !$ if (t /= 42) error stop 1
    !$ if (rt /= 3.5d0) error stop 2
    if (sum(x) /= 10200) error stop 3
    if (abs(sum(rx) - 10200.0d0) > 1.0d-9) error stop 4

    ! 2. Interaction with reduction and firstprivate
    k = 10
    s = 0
    t = -5
    !$omp parallel do default(private) shared(x) firstprivate(k) reduction(+:s)
    do i = 1, n
        t = i + k
        x(i) = t
        s = s + t
    end do
    !$omp end parallel do
    !$ if (t /= -5) error stop 5
    if (s /= 6050) error stop 6
    if (sum(x) /= 6050) error stop 7

    ! 3. Interaction with lastprivate
    last_val = -1
    t = 13
    !$omp parallel do default(private) shared(x) lastprivate(last_val)
    do i = 1, n
        t = 3 * i
        last_val = t
        x(i) = t
    end do
    !$omp end parallel do
    !$ if (t /= 13) error stop 8
    if (last_val /= 300) error stop 9

    ! 4. Unlisted local array and parameter constant, plus if/num_threads clauses
    buf = -7
    run_par = .true.
    nt = 2
    !$omp parallel do default(private) shared(x) if(run_par) num_threads(nt)
    do i = 1, n
        buf(1) = i
        buf(2) = i + mod_scale
        buf(3) = buf(1) + buf(2)
        buf(4) = buf(3) * 2
        x(i) = buf(4)
    end do
    !$omp end parallel do
    !$ if (any(buf /= -7)) error stop 11
    if (sum(x) /= 20800) error stop 12

    ! 5. Standalone parallel default(private) with inner do
    t = 88
    x = 0
    !$omp parallel default(private) shared(x)
    !$omp do
    do i = 1, n
        t = i * 4
        x(i) = t
    end do
    !$omp end do
    !$omp end parallel
    !$ if (t /= 88) error stop 13
    if (sum(x) /= 20200) error stop 14

    ! 6. Parallel sections default(private)
    t = 55
    s1 = 0
    s2 = 0
    !$omp parallel sections default(private) shared(s1, s2)
    !$omp section
    t = 11
    s1 = t + 1
    !$omp section
    t = 22
    s2 = t + 2
    !$omp end parallel sections
    !$ if (t /= 55) error stop 15
    if (s1 /= 12 .or. s2 /= 24) error stop 16

    ! 7. Optional end directive (no !$omp end parallel do), module var & block local
    mod_t = 77
    x = 0
    !$omp parallel do default(private) shared(x)
    do i = 1, n
        block
            integer :: blk_v
            blk_v = i + 1
            mod_t = blk_v * 2
            x(i) = mod_t
        end block
    end do
    !$ if (mod_t /= 77) error stop 17
    if (sum(x) /= 10300) error stop 18

    ! 8. Assumed-size array remains predetermined shared
    a = 0
    call fill_assumed_size(a, 10)
    if (sum(a) /= 165) error stop 19

    print *, "PASSED"
end program
