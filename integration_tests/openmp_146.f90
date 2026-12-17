program openmp_146
! A DO CONCURRENT inside an !$omp parallel do, which defines a variable the
! outer loop makes private: the inner loop adds no variable the threads of
! the outer loop would share.
implicit none
integer, parameter :: n = 20000, m = 8
integer :: i, j, t
integer :: c(m), d(n)

!$omp parallel do private(t, j, c) shared(d)
do i = 1, n
    t = i
    do concurrent (j = 1:m)
        if (j == 1) t = t + 5
        c(j) = j
    end do
    d(i) = t + c(m) - m
end do
!$omp end parallel do
do i = 1, n
    if (d(i) /= i + 5) then
        print *, "wrong", i, d(i)
        error stop 1
    end if
end do
print *, "ok"
end program
