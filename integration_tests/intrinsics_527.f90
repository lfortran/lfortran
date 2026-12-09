program intrinsics_527
! The mask of a reduction intrinsic may be of any logical kind. A non-default
! kind used to abort the compiler, because the instantiated function declared
! its mask parameter as default logical whatever the actual argument was.
implicit none
real :: y(5) = [-1.0, 2.0, -3.0, 4.0, 5.0]
integer :: iv(5) = [1, 2, 3, 4, 5]
logical(1), allocatable :: m1(:)
logical(2) :: m2(5)
logical(8) :: m8(5)

allocate(m1(size(y)))
m1 = y > 0.0
if (abs(maxval(y, mask=m1) - 5.0) > 1.0e-6) error stop
if (abs(minval(y, mask=m1) - 2.0) > 1.0e-6) error stop

m2 = iv > 2
if (sum(iv, mask=m2) /= 12) error stop
if (product(iv, mask=m2) /= 60) error stop

m8 = iv > 2
if (sum(iv, mask=m8) /= 12) error stop
if (iany(iv, mask=m8) /= 7) error stop
if (iall(iv, mask=m8) /= 0) error stop
if (iparity(iv, mask=m8) /= 2) error stop

print *, "ok"
end program
