program openmp_149
! Reductions of a parallel loop: the partial results of `-` are added, and
! MAX and MIN start from the extreme value of the kind they run over.
implicit none
integer, parameter :: n = 1000
integer :: i, s, p
integer(1) :: mx1, mn1, a1(n)
integer(2) :: mx2, mn2, a2(n)
integer(8) :: mx8, mn8, a8(n), s8
real(8) :: r
complex(8) :: z

s = 100
!$omp parallel do reduction(-:s)
do i = 1, 10
    s = s - i
end do
!$omp end parallel do
print *, s
if (s /= 45) error stop

s8 = 0
!$omp parallel do reduction(-:s8)
do i = 1, n
    s8 = s8 - int(i, 8)
end do
!$omp end parallel do
print *, s8
if (s8 /= -500500_8) error stop

r = 1000.0d0
!$omp parallel do reduction(-:r)
do i = 1, n
    r = r - 0.5d0
end do
!$omp end parallel do
print *, r
if (abs(r - 500.0d0) > 1d-9) error stop

do i = 1, n
    a1(i) = int(-100 + mod(i, 7), 1)
    a2(i) = int(-30000 + mod(i, 11), 2)
    a8(i) = -4000000000_8 + int(mod(i, 13), 8)
end do

mx1 = -huge(mx1)
mx2 = -huge(mx2)
mx8 = -huge(mx8)
!$omp parallel do reduction(max:mx1, mx2, mx8)
do i = 1, n
    mx1 = max(mx1, a1(i))
    mx2 = max(mx2, a2(i))
    mx8 = max(mx8, a8(i))
end do
!$omp end parallel do
print *, mx1, mx2, mx8
if (mx1 /= -94_1) error stop
if (mx2 /= -29990_2) error stop
if (mx8 /= -3999999988_8) error stop

do i = 1, n
    a1(i) = int(100 + mod(i, 7), 1)
    a2(i) = int(30000 + mod(i, 11), 2)
    a8(i) = 4000000000_8 + int(mod(i, 13), 8)
end do

mn1 = huge(mn1)
mn2 = huge(mn2)
mn8 = huge(mn8)
!$omp parallel do reduction(min:mn1, mn2, mn8)
do i = 1, n
    mn1 = min(mn1, a1(i))
    mn2 = min(mn2, a2(i))
    mn8 = min(mn8, a8(i))
end do
!$omp end parallel do
print *, mn1, mn2, mn8
if (mn1 /= 100_1) error stop
if (mn2 /= 30000_2) error stop
if (mn8 /= 4000000000_8) error stop

p = 1
!$omp parallel do reduction(*:p)
do i = 1, 10
    p = p * 2
end do
!$omp end parallel do
print *, p
if (p /= 1024) error stop

z = (0.0d0, 0.0d0)
!$omp parallel do reduction(+:z)
do i = 1, n
    z = z + cmplx(1.0d0, 2.0d0, 8)
end do
!$omp end parallel do
print *, z
if (abs(z - (1000.0d0, 2000.0d0)) > 1d-9) error stop
end program
