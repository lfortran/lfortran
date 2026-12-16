program openmp_131
! Blanks inside OpenMP clause parentheses and around delimiters
implicit none
integer :: i, j, s, s1, s2, m, x
integer :: a(4), b(4), c(2, 3)

a = 0
b = [10, 20, 30, 40]
x = 5

!$omp parallel do DEFAULT ( NONE ) PRIVATE ( i ) SHARED ( a , b ) FIRSTPRIVATE ( x ) SCHEDULE ( STATIC , 2 ) NUM_THREADS ( 2 )
do i = 1, 4
    a(i) = i + b(i) + x
end do
!$omp end parallel do
if (any(a /= [16, 27, 38, 49])) error stop

s = 0
m = 0
!$omp parallel do private( i ) reduction (+ : s) reduction (max : m) schedule( static )
do i = 1, 10
    s = s + i
    if (i > m) m = i
end do
!$omp end parallel do
if (s /= 55 .or. m /= 10) error stop

s1 = 0
s2 = 0
m = 0
!$omp parallel do private ( i ) REDUCTION ( + : s1 , s2 ) REDUCTION ( MAX : m ) SCHEDULE ( DYNAMIC , 2 )
do i = 1, 10
    s1 = s1 + i
    s2 = s2 + 2 * i
    if (i > m) m = i
end do
!$omp end parallel do
if (s1 /= 55 .or. s2 /= 110 .or. m /= 10) error stop

c = 0
!$omp parallel do private ( i , j ) shared ( c ) collapse ( 2 )
do j = 1, 3
    do i = 1, 2
        c(i, j) = i + 10 * j
    end do
end do
!$omp end parallel do
if (sum(c) /= 129) error stop

print *, "ok"
end program
