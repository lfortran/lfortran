! A variable in parentheses as an actual argument in a DO CONCURRENT loop
module gpu_parenthesized_argument_01_mod
    implicit none
contains
    pure subroutine twice(x, y)
        real, intent(in) :: x
        real, intent(out) :: y
        y = 2 * x
    end subroutine

    pure real function plus_one(x)
        real, intent(in) :: x
        plus_one = x + 1
    end function
end module

program gpu_parenthesized_argument_01
    use gpu_parenthesized_argument_01_mod
    implicit none
    real :: a(100), b(100), c(100)
    integer :: i

    a = [(real(i), i = 1, 100)]
    do concurrent (i = 1:100)
        call twice((a(i)), b(i))
        c(i) = plus_one((a(i)))
    end do
    if (any(b /= 2 * a)) error stop 1
    if (any(c /= a + 1)) error stop 2
    print *, "ok"
end program
