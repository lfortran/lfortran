module openmp_default_firstprivate_01_mod
    implicit none
    integer :: mod_s = 5
    integer, parameter :: mod_offset = 1
contains
    subroutine fill_assumed_size(a, n, scale)
        integer, intent(in) :: n, scale
        integer, intent(inout) :: a(*)
        integer :: i, tmp
        tmp = -99
        !$omp parallel do default(firstprivate)
        do i = 1, n
            tmp = scale * i + mod_offset
            a(i) = tmp
        end do
        !$omp end parallel do
        !$ if (tmp /= -99) error stop 10
    end subroutine
end module

program openmp_default_firstprivate_01
    use openmp_default_firstprivate_01_mod, only: mod_s, mod_offset, fill_assumed_size
    implicit none
    integer, parameter :: n = 100
    integer :: i, j, s, t, acc, last_val, s1, s2, nt, task_res, m, k, clen
    integer :: x(n), buf(4), a(10), mat(4, 5)
    integer, allocatable :: alloc_arr(:)
    real(8) :: rscale, rt, rx(n)
    logical :: run_par

    ! 1. Basic parallel do default(firstprivate) shared(x, rx)
    s = 2
    t = 42
    rscale = 2.0d0
    rt = 3.5d0
    x = 0
    rx = 0.0d0
    !$omp parallel do default(firstprivate) shared(x, rx)
    do i = 1, n
        t = s * i
        x(i) = t + 1
        rt = rscale * dble(i)
        rx(i) = rt + 1.0d0
    end do
    !$omp end parallel do
    !$ if (t /= 42) error stop 1
    !$ if (rt /= 3.5d0) error stop 2
    if (sum(x) /= 10200) error stop 3
    if (abs(sum(rx) - 10200.0d0) > 1.0d-9) error stop 4

    ! 2. Standalone parallel default(firstprivate) with inner do and mutation after do
    s = 2
    x = 0
    !$omp parallel default(firstprivate) shared(x)
    !$omp do
    do i = 1, n
        x(i) = s * i + 1
    end do
    !$omp end do
    s = -99
    !$omp end parallel
    !$ if (s /= 2) error stop 5
    if (sum(x) /= 10200) error stop 6

    ! 3. Interaction with private, reduction, and lastprivate
    s = 10
    acc = 0
    t = -5
    !$omp parallel do default(firstprivate) shared(x) private(t) reduction(+:acc)
    do i = 1, n
        t = i + s
        x(i) = t
        acc = acc + t
    end do
    !$omp end parallel do
    !$ if (t /= -5) error stop 7
    if (acc /= 6050) error stop 8
    if (sum(x) /= 6050) error stop 9

    last_val = -1
    s = 3
    t = 13
    !$omp parallel do default(firstprivate) shared(x) lastprivate(last_val)
    do i = 1, n
        t = s * i
        last_val = t
        x(i) = t
    end do
    !$omp end parallel do
    !$ if (t /= 13) error stop 11
    if (last_val /= 300) error stop 12

    ! 4. Implicit firstprivate fixed-size and allocatable arrays, plus if/num_threads
    buf = [1, 2, 3, 4]
    allocate(alloc_arr(3))
    alloc_arr = [10, 20, 30]
    run_par = .true.
    nt = 2
    x = 0
    !$omp parallel default(firstprivate) shared(x) if(run_par) num_threads(nt)
    !$omp do
    do i = 1, n
        x(i) = i + buf(1) + buf(4) + alloc_arr(2)
    end do
    !$omp end do
    buf = -7
    alloc_arr = -8
    !$omp end parallel
    !$ if (any(buf /= [1, 2, 3, 4])) error stop 13
    !$ if (any(alloc_arr /= [10, 20, 30])) error stop 14
    if (sum(x) /= 7550) error stop 15

    ! 5. Collapse(2) with predetermined private loop variables i, j
    s = 4
    mat = 0
    !$omp parallel do collapse(2) default(firstprivate) shared(mat)
    do i = 1, 4
        do j = 1, 5
            mat(i, j) = s + i + j
        end do
    end do
    !$omp end parallel do
    if (sum(mat) /= 190) error stop 16

    ! 6. Parallel sections default(firstprivate)
    s = 10
    t = 55
    s1 = 0
    s2 = 0
    !$omp parallel sections default(firstprivate) shared(s1, s2)
    !$omp section
    t = s + 1
    s1 = t
    !$omp section
    t = s + 2
    s2 = t
    !$omp end parallel sections
    !$ if (t /= 55) error stop 17
    if (s1 /= 11 .or. s2 /= 12) error stop 18

    ! 7. Optional end directive (no !$omp end parallel do), module var & block local
    mod_s = 5
    x = 0
    !$omp parallel do default(firstprivate) shared(x)
    do i = 1, n
        block
            integer :: blk_v
            blk_v = mod_s + i
            x(i) = blk_v
        end block
    end do
    if (sum(x) /= 5550) error stop 19

    ! 8. Assumed-size array remains predetermined shared in subroutine
    a = 0
    call fill_assumed_size(a, 10, 3)
    if (sum(a) /= 175) error stop 20

    ! 9. Task with default(firstprivate)
    s = 7
    task_res = 0
    !$omp parallel shared(task_res)
    !$omp single
    !$omp task default(firstprivate) shared(task_res)
    task_res = s * 3
    s = -55
    !$omp end task
    !$omp taskwait
    !$omp end single
    !$omp end parallel
    !$ if (s /= 7) error stop 21
    if (task_res /= 21) error stop 22

    ! 10. BLOCK local specification expressions (array bounds & char length, nested)
    m = 5
    k = 3
    task_res = 0
    clen = 0
    !$omp parallel shared(task_res, clen, m, k)
    !$omp single
    !$omp task default(firstprivate) shared(task_res, clen)
    block
        integer :: tmp(m)
        block
            character(len=k) :: str
            str = "abc"
            clen = len(str)
        end block
        tmp = 1
        task_res = sum(tmp)
    end block
    !$omp end task
    m = 0
    k = 0
    !$omp taskwait
    !$omp end single
    !$omp end parallel
    if (task_res /= 5) error stop 23
    if (clen /= 3) error stop 24

    print *, "PASSED"
end program
