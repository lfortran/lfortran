program openmp_loop_step_01
! Worksharing loops must honor the loop step (#17910)
implicit none
integer :: i, j, s, c, st
integer :: a(20), b(40), m(20,10)

! parallel do, positive and negative step
s = 0
!$omp parallel do reduction(+:s)
do i = 1, 20, 3
    s = s + i
end do
!$omp end parallel do
if (s /= 70) error stop 1

s = 0
!$omp parallel do reduction(+:s)
do i = 20, 1, -3
    s = s + i
end do
!$omp end parallel do
if (s /= 77) error stop 2

! step that does not divide the range exactly, given at runtime
st = 4
s = 0
c = 0
!$omp parallel do reduction(+:s,c)
do i = 3, 17, st
    s = s + i
    c = c + 1
end do
!$omp end parallel do
if (s /= 36 .or. c /= 4) error stop 3

! zero-trip loop
st = -2
c = 0
!$omp parallel do reduction(+:c)
do i = 1, 10, st
    c = c + 1
end do
!$omp end parallel do
if (c /= 0) error stop 4

! omp do inside parallel
s = 0
!$omp parallel reduction(+:s)
!$omp do
do i = 1, 20, 3
    s = s + i
end do
!$omp end do
!$omp end parallel
if (s /= 70) error stop 5

! collapse with steps in both loops
s = 0
c = 0
!$omp parallel do collapse(2) reduction(+:s,c)
do i = 1, 20, 3
    do j = 10, 1, -2
        s = s + i*j
        c = c + 1
    end do
end do
!$omp end parallel do
if (s /= 2100 .or. c /= 35) error stop 6

! collapse where both loops have zero trips
c = 0
!$omp parallel do collapse(2) reduction(+:c)
do i = 5, 1, 1
    do j = 5, 1, 1
        c = c + 1
    end do
end do
!$omp end parallel do
if (c /= 0) error stop 7

! scheduled loops with steps
s = 0
!$omp parallel do schedule(dynamic) reduction(+:s)
do i = 1, 20, 3
    s = s + i
end do
!$omp end parallel do
if (s /= 70) error stop 8

s = 0
!$omp parallel do schedule(static) reduction(+:s)
do i = 20, 1, -3
    s = s + i
end do
!$omp end parallel do
if (s /= 77) error stop 9

st = 4
s = 0
c = 0
!$omp parallel do schedule(guided) reduction(+:s,c)
do i = 3, 17, st
    s = s + i
    c = c + 1
end do
!$omp end parallel do
if (s /= 36 .or. c /= 4) error stop 10

c = 0
!$omp parallel do schedule(dynamic) reduction(+:c)
do i = 1, 10, -1
    c = c + 1
end do
!$omp end parallel do
if (c /= 0) error stop 11

! teams distribute with a step
a = 0
!$omp teams distribute num_teams(2)
do i = 1, 20, 3
    a(i) = a(i) + i
end do
!$omp end teams distribute
if (sum(a) /= 70 .or. count(a /= 0) /= 7 .or. a(19) /= 19) error stop 12

! distribute parallel do inside teams with a negative step
b = 0
!$omp teams num_teams(2)
!$omp distribute parallel do
do i = 40, 1, -3
    b(i) = b(i) + i
end do
!$omp end distribute parallel do
!$omp end teams
if (sum(b) /= 287 .or. count(b /= 0) /= 14 .or. b(1) /= 1 .or. b(40) /= 40) &
    error stop 13

! distribute inside teams with a step
b = 0
!$omp teams num_teams(3)
!$omp distribute
do i = 2, 40, 5
    b(i) = b(i) + i
end do
!$omp end distribute
!$omp end teams
if (sum(b) /= 156 .or. count(b /= 0) /= 8 .or. b(37) /= 37) error stop 14

! teams distribute collapse with steps in both loops
m = 0
!$omp teams distribute collapse(2) num_teams(2)
do i = 1, 20, 3
    do j = 10, 1, -2
        m(i,j) = m(i,j) + 1
    end do
end do
!$omp end teams distribute
if (sum(m) /= 35 .or. count(m /= 0) /= 35 .or. m(19,2) /= 1 .or. m(19,1) /= 0) &
    error stop 15

print *, "ok"
end program
