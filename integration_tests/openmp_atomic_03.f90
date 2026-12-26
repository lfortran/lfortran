! Atomic updates whose other operand is computed by statements of its own, such
! as a sum over an array, must not lose updates
module openmp_atomic_03_m
    implicit none
    type :: point
        integer :: x = 1
        real(8) :: v = 0.0d0
    end type
contains
    integer function total(a)
        integer, intent(in) :: a(:)
        total = sum(a)
    end function

    subroutine add_sum(s, w)
        integer, intent(inout) :: s
        integer, intent(in) :: w(:)
        !$omp atomic
        s = s + sum(w)
    end subroutine
end module

program openmp_atomic_03
    use openmp_atomic_03_m
    implicit none
    integer, parameter :: n = 100000
    integer :: i, w(3), added, subtracted, reversed, strided, called, elem(2)
    integer(8) :: long
    real(4) :: single
    real(8) :: product8, quotient
    type(point) :: p(3), res

    added = 0
    subtracted = 0
    reversed = 0
    strided = 0
    called = 0
    elem = 0
    long = 0_8
    single = 0.0
    product8 = 1.0d0
    quotient = 1.0d0

    !$omp parallel do num_threads(8) private(w)
    do i = 1, n
        w = 1
        !$omp atomic
        added = added + sum(w)
        !$omp atomic
        subtracted = subtracted - (2*sum(w) + w(1))
        !$omp atomic update
        reversed = dot_product(w, w) + reversed
        !$omp end atomic
        !$omp atomic
        strided = strided + total(p%x)
        call add_sum(called, w)
        !$omp atomic
        elem(w(2) + 1) = elem(w(2) + 1) + maxval(w)
        !$omp atomic
        long = long + sum(int(w, 8))
        !$omp atomic
        single = single + sum(real(w))
        !$omp atomic
        product8 = product8 * product(w - 2.0d0)
        !$omp atomic
        quotient = quotient / product(w - 2.0d0)
        !$omp atomic
        res%v = res%v + sum(real(w, 8))
    end do
    !$omp end parallel do

    print *, added, subtracted, reversed, strided, called, elem, long
    print *, single, product8, quotient, res%v
    if (added /= 3*n) error stop 1
    if (subtracted /= -7*n) error stop 2
    if (reversed /= 3*n) error stop 3
    if (strided /= 3*n) error stop 4
    if (called /= 3*n) error stop 5
    if (elem(1) /= 0 .or. elem(2) /= n) error stop 6
    if (long /= 3_8*n) error stop 7
    if (nint(single) /= 3*n) error stop 8
    if (nint(product8) /= 1) error stop 9
    if (nint(quotient) /= 1) error stop 10
    if (nint(res%v) /= 3*n) error stop 11
end program
