program gpu_broadcast_self_01
! An array assigned a scalar that reads the array itself, in the body of a
! do concurrent loop: the scalar is evaluated before any element of the
! array is defined (F2023 10.2.1.3), not again once the first elements
! have changed.
implicit none
integer :: out(1), i
do concurrent (i = 1:1)
    block
        integer :: t(4)
        t = 1
        t = ubound(t(t(1):4), 1)
        out(i) = t(4)
    end block
end do
print *, out
if (out(1) /= 4) error stop 1
end program
