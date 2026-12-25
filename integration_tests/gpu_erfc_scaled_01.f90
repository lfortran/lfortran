program gpu_erfc_scaled_01
! erfc_scaled on the device: small, large and negative arguments. The reference
! values were computed with mpmath.
implicit none
integer, parameter :: n = 8
real(4) :: x(n), y(n), r(n)
integer :: i
x = [-3.0, -0.5, 0.0, 0.75, 4.0, 10.0, 200.0, 1e30]
r = [16205.9889, 1.95236048, 1.0, 0.506937650, 0.136999458, 0.0561409927, &
    2.82091266e-3, 5.64189584e-31]
y = 0
do concurrent (i = 1:n)
    y(i) = erfc_scaled(x(i))
end do
print *, y
if (any(abs(y - r) > 1e-5*r)) error stop
end program
