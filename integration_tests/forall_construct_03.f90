program forall_construct_03
! FORALL constructs that several threads execute at the same time
implicit none
integer, parameter :: n = 100, m = 1000
integer :: a(n, m), b(n, m), first(n, m), top(m), i, j

do j = 1, m
    top(j) = n/2 + mod(j, n/2)
    do i = 1, n
        first(i, j) = i + j
    end do
end do

! a mask that the second statement changes
a = first
b = 0
!$omp parallel do private(i)
do j = 1, m
    forall (i = 1:n, mod(a(i, j), 2) == 0)
        b(i, j) = a(i, j) + i
        a(i, j) = 1
    end forall
end do
!$omp end parallel do
call check(1)

a = first
b = 0
do concurrent (j = 1:m)
    forall (i = 1:n, mod(a(i, j), 2) == 0)
        b(i, j) = a(i, j) + i
        a(i, j) = 1
    end forall
end do
call check(2)

! bounds that differ, and an assignment that reads other elements
a = first
b = 0
!$omp parallel do private(i)
do j = 1, m
    forall (i = 1:top(j))
        a(i, j) = a(top(j) + 1 - i, j)
        b(i, j) = a(i, j) + i
    end forall
end do
!$omp end parallel do
do j = 1, m
    do i = 1, n
        if (i <= top(j)) then
            if (a(i, j) /= first(top(j) + 1 - i, j)) error stop 5
            if (b(i, j) /= top(j) + 1 + j) error stop 6
        else
            if (a(i, j) /= first(i, j) .or. b(i, j) /= 0) error stop 7
        end if
    end do
end do
! regions that are not a loop: one thread executes the construct
a = first
b = 0
!$omp parallel num_threads(1)
j = 1
forall (i = 1:n, mod(a(i, j), 2) == 0)
    b(i, j) = a(i, j) + i
    a(i, j) = 1
end forall
!$omp end parallel
!$omp parallel
!$omp single
forall (i = 1:n, j = 2:top(1), mod(a(i, j), 2) == 0)
    b(i, j) = a(i, j) + i
    a(i, j) = 1
end forall
!$omp end single
!$omp workshare
forall (i = 1:n, j = top(1) + 1:m, mod(a(i, j), 2) == 0)
    b(i, j) = a(i, j) + i
    a(i, j) = 1
end forall
!$omp end workshare
!$omp end parallel
call check(8)
print *, "ok"

contains

    subroutine check(code)
    integer, intent(in) :: code
    integer :: p, q
    do q = 1, m
        do p = 1, n
            if (mod(p + q, 2) == 0) then
                if (a(p, q) /= 1 .or. b(p, q) /= 2*p + q) error stop code
            else
                if (a(p, q) /= first(p, q) .or. b(p, q) /= 0) error stop code
            end if
        end do
    end do
    end subroutine

end program
