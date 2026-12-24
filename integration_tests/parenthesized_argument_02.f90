! An actual argument in parentheses with an implicit interface
program parenthesized_argument_02
    implicit none
    integer :: n, a(3)
    integer, external :: parenthesized_argument_02_f
    common /parenthesized_argument_02_block/ n, a
    n = 1
    a = [1, 2, 3]
    call parenthesized_argument_02_s((n), (a), (a(2)))
    if (n /= 5 .or. any(a /= 6)) error stop 1
    if (parenthesized_argument_02_f((n)) /= 5) error stop 2
    if (n /= 7) error stop 3
    print *, "ok"
end program

subroutine parenthesized_argument_02_s(i, b, j)
    implicit none
    integer :: i, b(3), j, n, a(3)
    common /parenthesized_argument_02_block/ n, a
    n = 5
    a = 6
    if (i /= 1 .or. any(b /= [1, 2, 3]) .or. j /= 2) error stop 4
end subroutine

integer function parenthesized_argument_02_f(i)
    implicit none
    integer :: i, n, a(3)
    common /parenthesized_argument_02_block/ n, a
    n = 7
    parenthesized_argument_02_f = i
end function
