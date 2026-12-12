program gpu_lanes_reduce_04
! A loop inside one iteration of a parallel loop adds up its sum in the
! order the source gives, unless fast math permits another: the lanes of a
! SIMD-group or a warp would each add up every 32nd element and then
! combine what they hold, which regroups the sum. Each column of `a` holds
! 2**25, 1, -2**25, 1, ...: in the order of the source, every 1 that meets
! 2**25 is lost to rounding (a real(4) near 2**25 is a multiple of 4), so a
! column sums to 1, while a regrouped sum keeps other ones. An integer sum
! is exact in any order, and keeps its lanes.
implicit none
integer, parameter :: m = 40, n = 200
real :: a(n, m), s(m), t, ref
integer :: k(n, m), c(m), i, j, ci
do j = 1, m
    do i = 1, n
        select case (mod(i, 4))
        case (1)
            a(i, j) = 2.0**25
        case (3)
            a(i, j) = -2.0**25
        case default
            a(i, j) = 1
        end select
        k(i, j) = mod(3*i + j, 11) - 5
    end do
end do
do concurrent (j = 1:m) local(t, ci, i)
    t = 0
    ci = 0
    do i = 1, n
        t = t + a(i, j)
    end do
    do i = 1, n
        ci = ci + k(i, j)
    end do
    s(j) = t
    c(j) = ci
end do
do j = 1, m
    ref = 0
    do i = 1, n
        ref = ref + a(i, j)
    end do
    if (s(j) /= ref) error stop "real sum regrouped"
    if (s(j) /= 1) error stop "real sum"
    if (c(j) /= sum(k(:, j))) error stop "integer sum"
end do
print *, "ok"
end program
