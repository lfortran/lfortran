! A variable that a procedure called in a DO CONCURRENT loop takes by value: an
! array section or a derived type in parentheses, a derived type for a VALUE dummy
! argument, and one whose component the statement assigns element by element
module gpu_parenthesized_argument_02_mod
    implicit none
    type :: t
        integer :: k = 0
        integer :: z(3) = 0
    end type
contains
    pure subroutine ends(a, b)
        integer, intent(in) :: a(3)
        integer, intent(out) :: b
        b = a(1) + a(3)
    end subroutine
    pure subroutine component(a, b)
        type(t), intent(in) :: a
        integer, intent(out) :: b
        b = a%k + a%z(2)
    end subroutine
    pure integer function scaled(self, i)
        type(t), value :: self
        integer, intent(in) :: i
        self%k = self%k + 1
        scaled = self%k * i
    end function
    pure elemental integer function plus_k(a, b)
        type(t), intent(in) :: a
        integer, intent(in) :: b
        plus_k = a%k + b
    end function
    pure elemental subroutine add_k(a, b)
        type(t), value :: a
        integer, intent(inout) :: b
        b = a%k + b
    end subroutine
end module

program gpu_parenthesized_argument_02
    use gpu_parenthesized_argument_02_mod
    implicit none
    integer, parameter :: n = 64
    type(t) :: x(n), y
    integer :: a(3, n), b(n), c(n), d(n), i

    do i = 1, n
        a(:, i) = [1, 2, 3] * i
        x(i)%k = i
        x(i)%z = 2 * i
    end do
    y%k = 2
    do concurrent (i = 1:n)
        call ends((a(:, i)), b(i))
        call component((x(i)), c(i))
        d(i) = scaled(y, i)
    end do
    do i = 1, n
        if (b(i) /= 4 * i) error stop 1
        if (c(i) /= 3 * i) error stop 2
        if (d(i) /= 3 * i) error stop 3
    end do
    if (y%k /= 2) error stop 4
    do concurrent (i = 1:n)
        x(i)%z = plus_k(x(i), x(i)%z)
        call add_k(x(i), a(:, i))
    end do
    do i = 1, n
        if (any(x(i)%z /= 3 * i)) error stop 5
        if (any(a(:, i) /= [2, 3, 4] * i)) error stop 6
    end do
    print *, "ok"
end program
