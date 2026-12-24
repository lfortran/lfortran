module segment_sum_01_mod
    ! Sums over the segments of an array, as in a sparse matrix, whose bounds
    ! reference a function with a side effect
    implicit none
    integer :: calls = 0
contains
    integer function next(i)
        integer, intent(in) :: i
        calls = calls + 1
        next = i
    end function

    subroutine add_segments(offsets, col, a, x, s)
        integer, intent(in) :: offsets(:), col(:)
        real(8), intent(in) :: a(:), x(:)
        real(8), intent(out) :: s(:)
        integer :: i, k
        do i = 1, size(s)
            s(i) = 0
            do k = offsets(next(i)), offsets(next(i)+1)-1
                s(i) = s(i) + a(k)*x(col(k))
            end do
        end do
    end subroutine

    real(8) function add_all(offsets, col, a, x, n) result(s)
        integer, intent(in) :: offsets(:), col(:), n
        real(8), intent(in) :: a(:), x(:)
        integer :: i, k
        s = 0
        do i = 1, n
            do k = offsets(next(i)), offsets(next(i)+1)-1
                s = s + a(k)*x(col(k))
            end do
        end do
    end function
end module

program segment_sum_01
    use segment_sum_01_mod
    implicit none
    integer, parameter :: n = 41
    integer :: offsets(n+1), i
    integer, allocatable :: col(:)
    real(8), allocatable :: a(:)
    real(8) :: x(n), s(n)

    ! Segments of 0 to 40 elements
    offsets(1) = 1
    do i = 1, n
        offsets(i+1) = offsets(i) + i - 1
        x(i) = i
    end do
    allocate (col(offsets(n+1)-1), a(offsets(n+1)-1))
    a = 2
    do i = 1, size(col)
        col(i) = 1 + modulo(i, n)
    end do

    call add_segments(offsets, col, a, x, s)
    if (calls /= 2*n) error stop 1
    do i = 1, n
        if (abs(s(i) - 2*sum(x(col(offsets(i):offsets(i+1)-1)))) > 1.0d-9) error stop 2
    end do

    calls = 0
    if (abs(add_all(offsets, col, a, x, n) - sum(s)) > 1.0d-9) error stop 3
    if (calls /= 2*n) error stop 4
end program
