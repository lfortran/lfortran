module do_while_array_constructor_01_m
    implicit none
contains
    pure integer function times(a, b)
        integer, intent(in) :: a, b
        times = a*b
    end function
end module

program do_while_array_constructor_01
    ! An array constructor in the condition of a DO WHILE is evaluated before
    ! every iteration
    use do_while_array_constructor_01_m
    implicit none
    integer :: n, m, it, i, k
    n = 1
    it = 0
    do while (sum([n, n]) < 10)
        n = n + 1
        it = it + 1
        if (it > 20) error stop 1
    end do
    if (n /= 5 .or. it /= 4) error stop 2

    n = 0
    do while (size([(i, i=1, n)]) < 4)
        n = n + 1
        if (n > 20) error stop 3
    end do
    if (n /= 4) error stop 4

    ! nested constructors, with and without a function
    n = 3
    do while (sum([(sum([(times(i, k), k=1, n)]), i=1, 3)]) > 10)
        n = n - 1
        if (n < 0) error stop 5
    end do
    if (n /= 1) error stop 6
    n = 3
    do while (sum([(sum([(i*k, k=1, n)]), i=1, 3)]) > 10)
        n = n - 1
        if (n < 0) error stop 7
    end do
    if (n /= 1) error stop 8

    ! CYCLE evaluates the condition again, EXIT does not, and loops can be nested
    n = 0
    it = 0
    outer: do while (any([n, it] < 6))
        n = n + 1
        if (mod(n, 2) == 0) cycle outer
        m = 0
        do while (maxval([m, 1]) < n)
            m = m + 1
            if (m == 4) exit
        end do
        it = it + m
    end do outer
    if (n /= 6 .or. it /= 7) error stop 9
    print *, "ok"
end program
