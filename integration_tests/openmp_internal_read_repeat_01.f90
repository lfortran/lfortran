program openmp_internal_read_repeat_01
! Threads read repeat counts r*c and r* from their own internal files at the
! same time. The rest of a repeat belongs to one READ statement only.
implicit none
integer :: i, k, n, bad, stat
integer :: a(6), b(2), c
character(30) :: s

bad = 0
!$omp parallel do private(a, b, c, k, s, stat) reduction(+:bad) num_threads(4)
do i = 1, 40000
    k = mod(i, 97)
    write(s, '(a,i0,a)') '3*', k, ' 2*5 2* 7'
    a = -1
    b = -2
    c = -3
    read(s, *, iostat=stat) a(1:2), a(3:5), b, c
    if (stat /= 0) bad = bad + 1
    if (any(a /= [k, k, k, 5, 5, -1])) bad = bad + 1
    if (any(b /= -2)) bad = bad + 1
    if (c /= 7) bad = bad + 1
end do
!$omp end parallel do
print *, bad
if (bad /= 0) error stop

! A READ that leaves a part of a repeat does not affect the next one.
s = '5*4 6'
read(s, *) c
if (c /= 4) error stop
do n = 1, 2
    read(s(5:5), *) c
    if (c /= 6) error stop
end do
end program
