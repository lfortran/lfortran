! ERR= of WRITE statements in a parallel region: some iterations branch, others
! do not, and every thread has to use the status of its own statement.
program write_err_label_03
    implicit none
    integer, parameter :: n = 6000
    character(6) :: text(n), form(0:1)
    integer :: k, written, failed, bad

    text = "none"
    form = ["(i6)  ", "(f6.1)"]   ! the second one does not fit an integer
    written = 0
    failed = 0
    bad = 0
    !$omp parallel do default(none) shared(text, form) &
    !$omp& reduction(+:written, failed, bad) schedule(static, 1)
    do k = 1, n
        write(text(k), form(mod(k, 2)), err=70) k
        if (mod(k, 2) /= 0) bad = bad + 1
        write(text(k), 200, err=80) k + 1
        written = written + 1
        cycle
70      failed = failed + 1
        if (mod(k, 2) == 0) bad = bad + 1
        cycle
80      bad = bad + 1
    end do
    !$omp end parallel do

    if (bad /= 0) error stop 1
    if (failed /= n / 2) error stop 2
    if (written /= n / 2) error stop 3
    do k = 2, n, 2
        read(text(k), 200) bad
        if (bad /= k + 1) error stop 4
    end do
    print *, "ok"
200 format(i6)
end program
