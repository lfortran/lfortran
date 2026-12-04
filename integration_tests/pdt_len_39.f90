! Automatic arrays of a len PDT with a run-time len (8.3) passed to assumed
! (*) length dummies: assumed-shape (also with a non-default lower bound),
! explicit-shape, assumed-size, sequence association from an array element,
! and strided sections (15.5.2.5, 15.5.2.12).
module pdt_len_39_m
    implicit none

    type :: row(n)
        integer, len :: n
        integer :: v(n)
    end type

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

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

    integer function first_n_size(x, m)
        integer, intent(in) :: m
        type(row(*)), intent(in) :: x(*)
        integer :: i
        first_n_size = 0
        do i = 1, m
            first_n_size = first_n_size + x(i)%v(x(i)%n)
        end do
    end function

    subroutine check_lbounds(x)
        type(row(n=*)), intent(in) :: x(-1:)
        if (lbound(x, 1) /= -1) error stop "lbound"
        if (x(-1)%v(1) /= 101) error stop "x(-1)"
    end subroutine

    subroutine run(n)
        integer, intent(in) :: n
        type(row(n)) :: a(4)
        integer :: i
        do i = 1, 4
            a(i)%v = i
        end do
        if (sum_shape(a) /= n * 10) error stop "run: sum_shape(a)"
        if (sum_shape(a(2:4:2)) /= n * 6) error stop "run: section"
        call set_explicit(a, 4)
        if (a(3)%v(n) /= 300 + n) error stop "run: set_explicit"
        ! sequence association: the dummy x(1:2) is a(3:4)
        if (first_n_size(a(3), 2) /= 700 + 2 * n) error stop "run: seq assoc"
        call check_lbounds(a)
    end subroutine

end module

program pdt_len_39
    use pdt_len_39_m
    implicit none
    call run(rt(2))
    call run(rt(5))
    print *, "ok"
end program
