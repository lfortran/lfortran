! A block-private map whose extent each iteration computes, read only by a
! `sum` in the same block. Its workspace cannot be sized on the host, so the
! loop is offloaded only because the map needs no storage: it is forwarded
! into its read (gpu_private_map_forwarding), or else fused with the sum
! (gpu_private_reduction_fusion). Neither is a loop transformation that
! --gpu-loop-transforms selects: registered with --gpu-loop-transforms=none.
program gpu_private_map_forwarding_02
implicit none
integer, parameter :: m = 100
real :: y(m)
integer :: n, d
do concurrent (n = 1:m)
    block
        integer :: k
        k = 4 + mod(n, 3)
        block
            real :: codes(k)
            do concurrent (d = 1:k)
                codes(d) = real(d*n)
            end do
            y(n) = sum(codes)
        end block
    end block
end do
do n = 1, m
    if (abs(y(n) - real(n*(4 + mod(n, 3))*(5 + mod(n, 3))/2)) > 1e-3) error stop 1
end do
print *, sum(y)
end program
