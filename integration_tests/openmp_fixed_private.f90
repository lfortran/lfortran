program openmp_fixed_private
    implicit none
    integer, parameter :: width = 8, n = 1025
    integer :: i, j, idx(width)
    real(8) :: tmp(width), y(n)
    idx = -1
    tmp = -2
    !$omp parallel do private(idx,tmp,j)
    do i=1,n
        do j=1,width
            idx(j) = width+1-j
            tmp(j) = i+j
        end do
        y(i) = 0
        do j=1,width
            y(i) = y(i) + j*tmp(idx(j))
        end do
    end do
    !$omp end parallel do
    do i=1,n
        if (y(i) /= 36*i + 120) error stop 1
    end do
    !$ if (any(idx /= -1) .or. any(tmp /= -2)) error stop 2
end program
