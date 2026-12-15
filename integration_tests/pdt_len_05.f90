! Array components whose bounds are expressions in len parameters:
! non-default bounds (0:n, -n:0, n/2+1:n+3), products and sums of
! several len parameters, rank-2 components, and size/shape/lbound/ubound
! for constant and run-time len values (7.5.4.1 C755, 10.1.11).
module pdt_len_05_m
    implicit none
    type :: bounds(n, m)
        integer, len :: n, m
        integer :: zero_based(0:n)
        integer :: negative(-n:0)
        integer :: shifted(n/2 + 1:n + 3)
        real :: square(n*n)
        real :: summed(n + m)
        real :: grid(n, m)
        real :: lowgrid(0:m - 1, -1:n - 2)
        real :: maxed(max(n, m), 2)
    end type
    integer :: runtime_n = 0
contains
    pure integer function get_n()
        get_n = runtime_n
    end function

    subroutine check(x, n, m)
        type(bounds(*, *)), intent(inout) :: x
        integer, intent(in) :: n, m
        integer :: i
        if (x%n /= n .or. x%m /= m) error stop "params"
        if (lbound(x%zero_based, 1) /= 0 .or. ubound(x%zero_based, 1) /= n) error stop "zero_based"
        if (size(x%zero_based) /= n + 1) error stop "size(zero_based)"
        if (lbound(x%negative, 1) /= -n .or. ubound(x%negative, 1) /= 0) error stop "negative"
        if (lbound(x%shifted, 1) /= n/2 + 1) error stop "lbound(shifted)"
        if (ubound(x%shifted, 1) /= n + 3) error stop "ubound(shifted)"
        if (size(x%square) /= n*n) error stop "size(square)"
        if (size(x%summed) /= n + m) error stop "size(summed)"
        if (any(shape(x%grid) /= [n, m])) error stop "shape(grid)"
        if (any(lbound(x%lowgrid) /= [0, -1])) error stop "lbound(lowgrid)"
        if (any(ubound(x%lowgrid) /= [m - 1, n - 2])) error stop "ubound(lowgrid)"
        if (any(shape(x%maxed) /= [max(n, m), 2])) error stop "shape(maxed)"
        do i = 0, n
            x%zero_based(i) = i
        end do
        do i = -n, 0
            x%negative(i) = i
        end do
        if (sum(x%zero_based) /= n*(n + 1)/2) error stop "sum(zero_based)"
        if (sum(x%negative) /= -n*(n + 1)/2) error stop "sum(negative)"
        x%grid = 1.0
        x%grid(n, m) = 3.0
        if (sum(x%grid) /= real(n*m + 2)) error stop "sum(grid)"
    end subroutine

    subroutine runtime_case()
        type(bounds(get_n(), get_n() + 1)) :: y
        call check(y, runtime_n, runtime_n + 1)
    end subroutine
end module

program pdt_len_05
    use pdt_len_05_m
    implicit none
    type(bounds(4, 3)) :: a
    type(bounds(1, 6)) :: b

    call check(a, 4, 3)
    call check(b, 1, 6)

    runtime_n = 5 + command_argument_count()
    call runtime_case()
    runtime_n = 2 + command_argument_count()
    call runtime_case()

    block
        type(bounds(runtime_n, 2*runtime_n)) :: c
        call check(c, runtime_n, 2*runtime_n)
    end block

    print *, "ok"
end program
