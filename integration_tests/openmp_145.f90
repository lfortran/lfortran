program openmp_145
    implicit none
    integer :: a(4,2), b(-2:1)

    a = 0
    b = 0
    call update(4, -2, a, b)
    if (any(a(:,1) /= [0, 2, 3, 4])) error stop 1
    if (any(a(:,2) /= [0, 4, 6, 8])) error stop 2
    if (any(b /= [0, 4, 6, 8])) error stop 3
contains
    subroutine update(n, lo, x, y)
        integer, intent(in) :: n, lo
        integer, intent(inout) :: x(n,2), y(lo:lo+n-1)
        integer :: i

        do concurrent (i=2:n)
            x(i,1) = i
            x(i,2) = 2*i
            y(lo+i-1) = x(i,2)
        end do
        do concurrent (i=5:n)
            x(i-4,1) = i
        end do
    end subroutine
end program
