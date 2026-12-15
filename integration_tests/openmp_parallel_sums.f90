program openmp_parallel_sums
    implicit none
    integer :: i, count
    integer(8) :: total
    real :: weight
    real(8) :: squares

    count = 7
    total = -3
    weight = 2
    squares = 5
    do concurrent (i=1:1000) reduce(+:count,total,weight,squares)
        count = count + 1
        total = total + i
        weight = weight + 0.5
        squares = squares + real(i,8)**2
    end do
    if (count /= 1007 .or. total /= 500497) error stop 1
    if (weight /= 502 .or. squares /= 333833505) error stop 2
end program
