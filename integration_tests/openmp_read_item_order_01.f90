! What the items of a READ need is private to each thread.
program openmp_read_item_order_01
implicit none
integer :: k, n, i, st, a(40), wrong
character(200) :: line
wrong = 0
!$omp parallel do private(n, i, st, a, line) reduction(+:wrong) num_threads(4)
do k = 1, 2000
    n = 1 + mod(k, 40)
    write(line, "(41(i0,1x))") n, (i, i=1,n)
    a = 0; n = 1
    read(line, *, iostat=st) n, (a(i), i=1,n)
    if (st /= 0 .or. n /= 1 + mod(k, 40) .or. i /= n + 1 .or. sum(a) /= n*(n+1)/2) wrong = wrong + 1
    line = "2 3 x"
    read(line, *, iostat=st) n, a(1:n)
    if (st <= 0 .or. n /= 2 .or. a(1) /= 3) wrong = wrong + 1
end do
!$omp end parallel do
if (wrong /= 0) error stop
end program
