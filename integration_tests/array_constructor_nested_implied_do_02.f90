module array_constructor_nested_implied_do_02_m
    ! An item of an array constructor that is evaluated into a temporary is
    ! evaluated in the implied DO loops whose variables it uses
    implicit none
contains
    pure integer function times(a, b)
        integer, intent(in) :: a, b
        times = a*b
    end function

    pure function both(a, b) result(r)
        integer, intent(in) :: a, b
        integer :: r(2)
        r = [a + b, a - b]
    end function

    pure integer function total(a)
        integer, intent(in) :: a(:)
        total = sum(a) + size(a)
    end function

    subroutine check(a, expected, code)
        integer, intent(in) :: a(:), expected(:), code
        if (size(a) /= size(expected)) error stop code
        if (any(a /= expected)) error stop code
    end subroutine
end module

program array_constructor_nested_implied_do_02
    use array_constructor_nested_implied_do_02_m
    implicit none
    integer :: w(2, 3), r(2), s(3), i, j, k, l, n
    character(20) :: line
    w = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    n = 3

    ! three and four levels, also with bounds that depend on an outer loop
    r = [(sum([(sum([(l*k, l=1, 2)]), k=1, 3)]), i=1, 2)]
    if (any(r /= 18)) error stop 1
    r = [(sum([(sum([(times(l, k), l=1, 2)]), k=1, 3)]), i=1, 2)]
    if (any(r /= 18)) error stop 2
    r = [(sum([(sum([(l*k, l=1, 2)])*times(i, 1), k=1, 3)]), i=1, 2)]
    if (any(r /= [18, 36])) error stop 3
    s = [(sum([(maxval([(times(l, k), l=1, 2)]), k=1, i)]), i=1, n)]
    if (any(s /= [2, 6, 12])) error stop 4
    s = [(sum([(sum([(sum([(l*k + i*j, l=1, k)]), k=1, j)]), j=1, i)]), i=1, 3)]
    if (any(s /= [2, 22, 108])) error stop 5
    if (sum([(sum([(sum([(l*k + i, l=1, 2)]), k=1, 3)]), i=1, 2)]) /= 54) error stop 6

    ! whole array items and functions with array results or arguments
    s = [(sum([(times(k, i), k=1, 2)]) + sum([(w(:, k), k=1, 2)]), i=1, 3)]
    if (any(s /= [13, 16, 19])) error stop 7
    r = [(sum([(w(:, k)*i, k=1, 3)]), i=1, 2)]
    if (any(r /= [21, 42])) error stop 8
    r = [(sum([(both(k, i), k=1, 3)]), i=1, 2)]
    if (any(r /= 12)) error stop 9
    r = [(total([(total([(times(l, k), l=1, 2)]), k=1, i)]), i=1, 2)]
    if (any(r /= [6, 15])) error stop 10

    ! next to an item that is a function with an array result
    call check([both(1, 2), (sum([(l*k, l=1, 2)]), k=1, 3)], [3, -1, 3, 6, 9], 11)
    call check([both(1, 2), (total([k, k + 1]), k=1, 3)], [3, -1, 5, 7, 9], 12)
    call check([(sum([both(1, j), (sum([(l*k + j, l=1, 2)]), k=1, 3)]), j=1, 2)], &
        [26, 32], 13)

    ! outside of assignments
    if (any([(sum([(sum([(l*k, l=1, 2)]), k=1, 3)]) /= 18, i=1, 2)])) error stop 14
    write (line, '(2i5)') (sum([(sum([(l*k + i, l=1, 2)]), k=1, 2)]), i=1, 2)
    if (line /= "   13   17") error stop 15
    do j = 1, 2
        call check([(sum([(sum([(times(l, k) + j, l=1, 2)]), k=1, i)]), i=1, j)], &
            [(3*i*(i + 1)/2 + 2*i*j, i=1, j)], 16)
    end do
    print *, "ok"
end program
