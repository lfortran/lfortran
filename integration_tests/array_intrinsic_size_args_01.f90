! The size of the result of an array intrinsic depends on one of its arguments,
! and that argument changes in a loop. With --fast, the function calls in it are
! inlined, once for the size and once for the value.
program array_intrinsic_size_args_01
implicit none
integer :: i, k, m(2,3), n(2,3,4)
integer :: f(6) = [1, 2, 3, 4, 5, 6]
integer, allocatable :: a(:), r(:), r2(:,:)

a = [1, 2, 3, 4, 5, 6]
m = reshape(a, [2, 3])
n = reshape([(k, k = 1, 24)], [2, 3, 4])

do i = 1, 6
    ! MASK of PACK: scalar and array
    r = pack(a, mod(i, 2) == 0)
    if (size(r) /= merge(6, 0, i == 2 .or. i == 4 .or. i == 6)) error stop 1
    if (size(r) > 0) then
        if (any(r /= a)) error stop 2
    end if
    r = pack(f, mod(i, 3) /= 0)
    if (size(r) /= merge(0, 6, i == 3 .or. i == 6)) error stop 3
    if (size(r) > 0) then
        if (any(r /= f)) error stop 4
    end if
    r = pack(a, mod(a, i + 1) == 0)
    if (size(r) /= 6/(i + 1)) error stop 5
    do k = 1, size(r)
        if (r(k) /= k*(i + 1)) error stop 6
    end do

    ! DIM of reductions
    r = sum(m, mod(i, 2) + 1)
    if (i == 1 .or. i == 3 .or. i == 5) then
        if (size(r) /= 2) error stop 7
        if (any(r /= [9, 12])) error stop 8
    else
        if (size(r) /= 3) error stop 9
        if (any(r /= [3, 7, 11])) error stop 10
    end if
    r = maxval(m, mod(i, 2) + 1)
    if (i == 1 .or. i == 3 .or. i == 5) then
        if (size(r) /= 2) error stop 11
        if (any(r /= [5, 6])) error stop 12
    else
        if (size(r) /= 3) error stop 13
        if (any(r /= [2, 4, 6])) error stop 14
    end if
    r = count(m > 2, mod(i, 2) + 1)
    if (i == 1 .or. i == 3 .or. i == 5) then
        if (size(r) /= 2) error stop 15
        if (any(r /= [2, 2])) error stop 16
    else
        if (size(r) /= 3) error stop 17
        if (any(r /= [0, 2, 2])) error stop 18
    end if
    r = minloc(m, dim=mod(i, 2) + 1)
    if (i == 1 .or. i == 3 .or. i == 5) then
        if (size(r) /= 2) error stop 19
    else
        if (size(r) /= 3) error stop 20
    end if
    if (any(r /= 1)) error stop 21
    ! Rank 2 results: DIM occurs in the size of each dimension
    r2 = maxval(n, mod(i, 3) + 1)
    if (i == 1 .or. i == 4) then
        if (any(shape(r2) /= [2, 4])) error stop 22
        if (r2(1, 1) /= 5 .or. r2(2, 4) /= 24) error stop 23
    else if (i == 2 .or. i == 5) then
        if (any(shape(r2) /= [2, 3])) error stop 24
        if (r2(1, 1) /= 19 .or. r2(2, 3) /= 24) error stop 25
    else
        if (any(shape(r2) /= [3, 4])) error stop 26
        if (r2(1, 1) /= 2 .or. r2(3, 4) /= 24) error stop 27
    end if

    ! NCOPIES and DIM of SPREAD
    r2 = spread(a, 2, mod(i, 3) + 1)
    if (size(r2, 1) /= 6) error stop 28
    if (size(r2, 2) /= merge(1, merge(2, 3, i == 1 .or. i == 4), i == 3 .or. i == 6)) error stop 29
    do k = 1, size(r2, 2)
        if (any(r2(:, k) /= a)) error stop 30
    end do
    r2 = spread(a, mod(i, 2) + 1, 2)
    if (i == 1 .or. i == 3 .or. i == 5) then
        if (any(shape(r2) /= [6, 2])) error stop 31
        if (any(r2(:, 1) /= a) .or. any(r2(:, 2) /= a)) error stop 32
    else
        if (any(shape(r2) /= [2, 6])) error stop 33
        if (any(r2(1, :) /= a) .or. any(r2(2, :) /= a)) error stop 34
    end if
end do
print *, "ok"
end program
