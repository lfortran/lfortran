program openmp_internal_read_decimal_01
! Threads read from their own internal files at the same time, with and without
! DECIMAL=. The decimal edit mode belongs to one READ statement only.
implicit none
integer :: i, bad, stat
real(8) :: a, b(2)
complex :: z
character(3) :: c
character(40) :: s

bad = 0
!$omp parallel do private(a, b, z, c, s, stat) reduction(+:bad) num_threads(4)
do i = 1, 40000
    a = 0
    b = 0
    z = 0
    c = ' '
    if (mod(i, 2) == 0) then
        s = '1,5;2*2,25;(0,5;4,0) xy'
        read(s, *, decimal='comma', iostat=stat) a, b, z, c
        if (c /= 'xy') bad = bad + 1
    else
        s = '1.5,2*2.25,(0.5,4.0),xy,z'
        read(s, *, iostat=stat) a, b, z, c
        if (c /= 'xy') bad = bad + 1
    end if
    if (stat /= 0) bad = bad + 1
    if (a /= 1.5d0) bad = bad + 1
    if (any(b /= 2.25d0)) bad = bad + 1
    if (z /= (0.5, 4.0)) bad = bad + 1
end do
!$omp end parallel do
print *, bad
if (bad /= 0) error stop

! DECIMAL='COMMA' does not affect the next statement, also after an error.
s = '1,5 x'
read(s, *, decimal='comma', iostat=stat) a, b(1)
if (stat <= 0) error stop
if (a /= 1.5d0) error stop
s = '1.5,2.5'
read(s, *, decimal='point') b
if (any(b /= [1.5d0, 2.5d0])) error stop
b = 0
read(s, *) b
if (any(b /= [1.5d0, 2.5d0])) error stop
end program
