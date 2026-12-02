module openmp_declare_simd_1_mod
    ! `declare simd` in module procedures, with and without a name
    implicit none
contains
    function add_two(x) result(y)
!$omp declare simd
        integer, intent(in) :: x
        integer :: y
        y = x + 2
    end function

    function scale(a, x) result(y)
!$omp declare simd(scale) uniform(a) simdlen(4) notinbranch
        real, intent(in) :: a, x
        real :: y
        y = a * x
    end function
end module

function add_one(x) result(y)
    ! `declare simd` in the specification part of an external function
    implicit none
!$omp declare simd
    integer, intent(in) :: x
    integer :: y
    y = x + 1
end function

function add_three(x) result(y)
    ! `declare simd` naming the enclosing procedure
    implicit none
!$OMP DECLARE SIMD (add_three) LINEAR(x:1) INBRANCH
    integer, intent(in) :: x
    integer :: y
    y = x + 3
end function

subroutine axpy(n, a, x, y)
    ! `declare simd` after the declarations of a subroutine
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: a, x(n)
    real, intent(inout) :: y(n)
!$omp declare simd(axpy) uniform(n, a)
    integer :: i
    do i = 1, n
        y(i) = y(i) + a * x(i)
    end do
end subroutine

program openmp_declare_simd_1
    use openmp_declare_simd_1_mod, only: add_two, scale
    implicit none
    interface
        function add_one(x) result(y)
            integer, intent(in) :: x
            integer :: y
        end function
        function add_three(x) result(y)
            integer, intent(in) :: x
            integer :: y
        end function
        subroutine axpy(n, a, x, y)
            integer, intent(in) :: n
            real, intent(in) :: a, x(n)
            real, intent(inout) :: y(n)
        end subroutine
    end interface
    integer :: i, s(8)
    real :: x(8), y(8)

    do i = 1, 8
        s(i) = add_one(i) + add_two(i) + add_three(i)
    end do
    do i = 1, 8
        if (s(i) /= 3 * i + 6) error stop
    end do

    if (abs(scale(2.0, 3.5) - 7.0) > 1e-6) error stop

    x = [(real(i), i = 1, 8)]
    y = 1.0
    call axpy(8, 2.0, x, y)
    do i = 1, 8
        if (abs(y(i) - (1.0 + 2.0 * i)) > 1e-6) error stop
    end do
    print *, s(1), s(8), y(8)
end program
