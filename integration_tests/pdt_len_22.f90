! Arrays of a len PDT with a constant len passed to assumed (*) length
! dummies: assumed-shape (also with a non-default lower bound) and
! explicit-shape with a non-constant bound (15.5.2.5); sections of a rank-2
! array. All elements of an array share the same len (3.3).
module pdt_len_22_m
    implicit none

    type :: row(n)
        integer, len :: n
        integer :: v(n)
    end type

contains

    integer function sum_shape(x)
        type(row(*)), intent(in) :: x(:)
        integer :: i
        sum_shape = 0
        do i = 1, size(x)
            if (size(x(i)%v) /= x(i)%n) error stop "sum_shape: size"
            sum_shape = sum_shape + sum(x(i)%v)
        end do
    end function

    subroutine set_explicit(x, m)
        integer, intent(in) :: m
        type(row(*)), intent(inout) :: x(m)
        integer :: i, j
        do i = 1, m
            do j = 1, x(i)%n
                x(i)%v(j) = 100 * i + j
            end do
        end do
    end subroutine

    subroutine check_lbounds(x)
        type(row(n=*)), intent(in) :: x(-1:)
        if (lbound(x, 1) /= -1) error stop "lbound"
        if (x(-1)%v(1) /= 101) error stop "x(-1)"
    end subroutine

end module

program pdt_len_22
    use pdt_len_22_m
    implicit none
    type(row(3)) :: b(2, 2)

    b(1, 1)%v = 1
    b(2, 1)%v = 2
    b(1, 2)%v = 3
    b(2, 2)%v = 4
    if (b(2, 1)%n /= 3) error stop "b%n"
    if (sum_shape(b(:, 2)) /= 21) error stop "sum_shape(b(:,2))"
    if (sum_shape(b(1, :)) /= 12) error stop "sum_shape(b(1,:))"
    call set_explicit(b, 4)
    if (b(2, 2)%v(3) /= 403) error stop "set_explicit(b)"
    call check_lbounds(b(:, 1))
    print *, "ok"
end program
