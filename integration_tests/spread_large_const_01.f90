program spread_large_const_01
    ! Large spread of a rank-1 or scalar constant runs at run time instead of
    ! folding into a huge ArrayConstant, and large ArrayConstant assignments
    ! copy from a named constant in a loop instead of unrolling (#18061).
    implicit none
    integer :: i_, k
    integer, parameter :: v(10000) = [(mod(i_, 7), i_ = 1, 10000)]
    integer, parameter :: p(2, 3) = spread([1, 2], 2, 3)
    integer, parameter :: ps(4) = spread(7, 1, 4)
    character(2), parameter :: pc(3) = spread("ab", 1, 3)
    integer :: x(10000, 20)
    integer :: y(50000)
    integer :: r(100, 100)

    x = spread(v, 2, 20)
    if (sum(x) /= 599960) error stop 1
    do k = 1, 20
        if (any(x(:, k) /= v)) error stop 2
    end do

    y = spread(3, 1, 50000)
    if (sum(y) /= 150000) error stop 3
    if (y(1) /= 3 .or. y(50000) /= 3) error stop 4

    r = reshape(v, [100, 100])
    if (sum(r) /= 29998) error stop 5
    if (r(1, 1) /= 1 .or. r(100, 100) /= mod(10000, 7)) error stop 6

    if (sum(p) /= 9) error stop 7
    if (any(p(:, 3) /= [1, 2])) error stop 8
    if (sum(ps) /= 28) error stop 9
    if (any(pc /= ["ab", "ab", "ab"])) error stop 10
    print *, sum(x), sum(y), sum(r)
end program
