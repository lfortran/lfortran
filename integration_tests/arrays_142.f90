program arrays_142
    implicit none
    integer :: a(3) = [2, 2, 2]
    integer :: b(6) = [2, 99, 2, 99, 2, 99]
    integer :: c(3) = [1, 1, 1]
    integer :: r(8) = [1, 2, 3, 4, 5, 6, 7, 8]
    integer :: res

    call sub(a(1:3), r, res)
    if (res /= 36) error stop

    call sub(b(1:6:2), r, res)
    if (res /= 36) error stop

    call sub(c + 1, r, res)
    if (res /= 36) error stop

    call sub_sec(a, r(1:4), res)
    if (res /= 10) error stop

    call sub_sec(a(1:3), r(1:4), res)
    if (res /= 10) error stop

    res = fn(a(1:3), r)
    if (res /= 36) error stop

contains

    subroutine sub(n, x, total)
        integer, intent(in) :: n(3)
        integer, intent(in) :: x(product(n))
        integer, intent(out) :: total
        total = sum(x)
    end subroutine

    subroutine sub_sec(n, x, total)
        integer, intent(in) :: n(3)
        integer, intent(in) :: x(product(n(1:2)))
        integer, intent(out) :: total
        total = sum(x)
    end subroutine

    integer function fn(n, x) result(total)
        integer, intent(in) :: n(3)
        integer, intent(in) :: x(product(n))
        total = sum(x)
    end function

end program
