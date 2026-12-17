! A parallel loop passes a variable the program cannot define -- an
! intent(in) dummy argument, a named constant, a protected module variable,
! the index of a DO loop around it -- to a procedure whose dummy argument
! has no intent. The procedure leaves it alone, so the loop defines nothing
! in it, and nothing is stored back into it after the loop.
module gpu_liveout_undefinable_01_c
implicit none
integer, protected :: three = 3
end module

module gpu_liveout_undefinable_01_m
use gpu_liveout_undefinable_01_c, only: three
implicit none
integer, parameter :: two = 2
contains
    real function scaled(a, k)
        real :: a
        integer :: k
        scaled = a * k
    end function

    subroutine scale(r, a, k)
        real, intent(out) :: r
        real, intent(in) :: a
        integer :: k
        r = a * k
    end subroutine

    ! A function reference, in an offloaded target loop.
    subroutine by_function(n, x, y)
        integer, intent(in) :: n
        real, intent(in) :: x(:)
        real, intent(out) :: y(:)
        integer :: i
        !$omp target map(to: x) map(from: y)
        !$omp teams
        !$omp distribute parallel do
        do i = 1, size(x)
            y(i) = scaled(x(i), n)
        end do
        !$omp end distribute parallel do
        !$omp end teams
        !$omp end target
    end subroutine

    ! A subroutine call, in a parallel do.
    subroutine by_call(n, x, y)
        integer, intent(in) :: n
        real, intent(in) :: x(:)
        real, intent(out) :: y(:)
        integer :: i
        !$omp parallel do
        do i = 1, size(x)
            call scale(y(i), x(i), n)
        end do
        !$omp end parallel do
    end subroutine

    ! A named constant.
    subroutine by_constant(x, y)
        real, intent(in) :: x(:)
        real, intent(out) :: y(:)
        integer :: i
        !$omp parallel do
        do i = 1, size(x)
            y(i) = scaled(x(i), two)
        end do
        !$omp end parallel do
    end subroutine

    ! A protected module variable, outside its module.
    subroutine by_protected(x, y)
        real, intent(in) :: x(:)
        real, intent(out) :: y(:)
        integer :: i
        !$omp parallel do
        do i = 1, size(x)
            call scale(y(i), x(i), three)
        end do
        !$omp end parallel do
    end subroutine

    ! The index of the DO loop around the parallel loop.
    subroutine by_index(x, y)
        real, intent(in) :: x(:)
        real, intent(out) :: y(:, :)
        integer :: i, j
        do j = 1, size(y, 2)
            !$omp parallel do
            do i = 1, size(x)
                call scale(y(i, j), x(i), j)
            end do
            !$omp end parallel do
        end do
    end subroutine
end module

program gpu_liveout_undefinable_01
use gpu_liveout_undefinable_01_m
implicit none
integer, parameter :: n = 4096
real :: x(n), y(n), z(n, 3)
integer :: i, j
do i = 1, n
    x(i) = i
end do
call by_function(2, x, y)
do i = 1, n
    if (abs(y(i) - 2.0*i) > 1e-3) error stop 1
end do
y = 0
call by_call(3, x, y)
do i = 1, n
    if (abs(y(i) - 3.0*i) > 1e-3) error stop 2
end do
y = 0
call by_constant(x, y)
do i = 1, n
    if (abs(y(i) - 2.0*i) > 1e-3) error stop 3
end do
y = 0
call by_protected(x, y)
do i = 1, n
    if (abs(y(i) - 3.0*i) > 1e-3) error stop 5
end do
call by_index(x, z)
do j = 1, 3
    do i = 1, n
        if (abs(z(i, j) - real(j)*i) > 1e-3) error stop 4
    end do
end do
print *, "ok"
end program
