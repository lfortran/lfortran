program gpu_erfc_scaled_02
! erfc_scaled of real(8) on the device has the accuracy of real(8), also where
! a real(4) overflows or underflows. The reference values were computed with
! mpmath.
implicit none
integer, parameter :: n = 13
real(8) :: x(n), y(n), r(n)
integer :: i
x = [-26.5d0, -20d0, -9.75d0, -5d0, -1d0, 0d0, 0.5d0, 3d0, 8d0, 9.875d0, &
    30d0, 1d50, 1d300]
r = [1.9245531624185688d305, 1.0442939379528288d174, 3.8561079350216616d41, &
    144009798674.66104d0, 5.0089800807622835d0, 1.0000000000000000d0, &
    0.61569034419292587d0, 0.17900115118138995d0, 0.069985166200880928d0, &
    0.056844573501812038d0, 0.018795888861416751d0, 5.6418958354775629d-51, &
    5.6418958354775629d-301]
y = 0
do concurrent (i = 1:n)
    y(i) = erfc_scaled(x(i))
end do
print *, y
if (any(abs(y - r) > 1d-14*r)) error stop
end program
