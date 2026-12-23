! Threads that read internal files whose items depend on each other
program openmp_read_formatted_01
    implicit none
    integer :: i, k, n, bad, a(9), l(9), l0(9)
    character(18) :: s
    character(9) :: ds

    l0 = [1, 2, 3, 4, 5, 6, 7, 8, 9]
    s = ' 1 2 3 4 5 6 7 8 9'
    do i = 1, 9
        ds(i:i) = achar(i)
    end do
    bad = 0
    !$omp parallel do private(i, k, n, a, l) shared(l0, s, ds) reduction(+:bad)
    do i = 1, 200000
        n = 1 + mod(i, 7)
        a = 0
        k = 1
        read(s, '(9i2)') (l(k), k=1,n), a(count(l0 <= k))
        if (a(n+1) /= n+1 .or. sum(a) /= n+1) bad = bad + 1
        ! A later item changes the bound of the loop
        a = 0
        k = 1
        read(s, '(9i2)') (l(k), k=1,n), n, a(ichar(ds(k:k)))
        if (n /= mod(i, 7) + 2 .or. a(n) /= n+1 .or. sum(a) /= n+1) bad = bad + 1
    end do
    !$omp end parallel do
    if (bad /= 0) error stop
    print *, "ok"
end program
