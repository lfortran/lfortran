program do_concurrent_31
! A variable of LOCAL locality of a DO CONCURRENT nested in another one
! belongs to an iteration of the outer loop (#20644).
implicit none
integer, parameter :: n = 4000, m = 50
real(8) :: b(n, m), t, w(3)
integer :: i, j, k, bad

do concurrent (i = 1:n)
    do concurrent (j = 1:m) local(t)
        t = real(i, 8) * j
        do k = 1, 20
            t = t + 1
        end do
        b(i, j) = t
    end do
end do
bad = 0
do i = 1, n
    do j = 1, m
        if (abs(b(i, j) - (real(i, 8)*j + 20)) > 1d-9) bad = bad + 1
    end do
end do
print *, "bad =", bad
if (bad /= 0) error stop

do concurrent (i = 1:n)
    do concurrent (j = 1:m) local(w)
        do k = 1, 3
            w(k) = real(i, 8) * j + k
        end do
        b(i, j) = sum(w)
    end do
end do
do i = 1, n
    do j = 1, m
        if (abs(b(i, j) - (3*real(i, 8)*j + 6)) > 1d-9) error stop
    end do
end do
end program
