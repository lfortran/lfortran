program openmp_clause_split_1
    ! A blank after a nested parenthesis inside an OpenMP clause
    implicit none
    integer :: a(4), b(4), c(4), i

    a = [1, 2, 3, 4]
    b = 0
!$omp target map(tofrom: a(1:4), b)
    do i = 1, 4
        b(i) = 2*a(i)
    end do
!$omp end target
    print *, b
    if (any(b /= [2, 4, 6, 8])) error stop

    c = 0
!$omp target map(to: a(1:4), b(1:4)) map(tofrom: c)
    do i = 1, 4
        c(i) = a(i) + b(i)
    end do
!$omp end target
    print *, c
    if (any(c /= [3, 6, 9, 12])) error stop
end program
