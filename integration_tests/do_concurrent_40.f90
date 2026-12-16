program do_concurrent_40
! Arrays each iteration defines distinct elements or sections of, with a
! subscript that is the index of the loop plus an offset the loop does not
! change, stay shared, as does an array defined through a subscript the
! compiler cannot prove distinct, which the program reads after the loop.
! An array the program does not read after the loop, of which each
! iteration defines its own element (`tmp`), needs no copy either.
implicit none
integer, parameter :: n = 2048, nb = 64, m = 4
integer :: a(n), b(nb + 1, nb), c(m, n), idx(n), d(n), tmp(n), e(n)
integer :: i, j, off

off = 1
b = 0
do concurrent (i = 1:n)
    a(i) = 2*i
end do
do concurrent (j = 1:nb, i = 1:nb)
    b(i + off, j) = i + 100*j
end do
do concurrent (i = 1:n)
    c(:, i) = i
end do
do i = 1, n
    idx(i) = n + 1 - i
end do
d = 0
do concurrent (i = 1:n)
    d(idx(i)) = i
end do
do concurrent (i = 1:n)
    tmp(i) = 3*i
    e(i) = tmp(i) + 1
end do
do i = 1, n
    if (a(i) /= 2*i) error stop 1
    if (any(c(:, i) /= i)) error stop 3
    if (d(i) /= n + 1 - i) error stop 4
    if (e(i) /= 3*i + 1) error stop 6
end do
do i = 1, nb
    if (b(1, i) /= 0) error stop 5
    do j = 1, nb
        if (b(j + 1, i) /= j + 100*i) error stop 2
    end do
end do
print *, "ok"
end program
