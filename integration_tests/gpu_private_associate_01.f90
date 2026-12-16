! An array each iteration of a do concurrent uses as a temporary, whose size
! an ASSOCIATE construct around the loop names. The associate name holds a
! value computed on entry, and asking an array its size does not access its
! elements, so each thread still has a copy of its own of the array: of
! the locality the compiler gives it, and of the LOCAL locality the source
! gives it.
module gpu_private_associate_01_m
implicit none
contains
    subroutine inferred(n, x, y)
        integer, intent(in) :: n
        real, intent(in) :: x(n)
        real, intent(out) :: y(n)
        real :: w(4)
        integer :: i, k
        associate (m => size(w))
            do concurrent (i = 1:n)
                do k = 1, m
                    w(k) = x(i) + k
                end do
                y(i) = sum(w)
            end do
        end associate
    end subroutine

    subroutine explicit(n, x, y)
        integer, intent(in) :: n
        real, intent(in) :: x(n)
        real, intent(out) :: y(n)
        real :: w(4)
        integer :: i, k
        associate (m => size(w))
            do concurrent (i = 1:n) local(w)
                do k = 1, m
                    w(k) = 2*x(i) + k
                end do
                y(i) = sum(w)
            end do
        end associate
    end subroutine
end module

program gpu_private_associate_01
use gpu_private_associate_01_m
implicit none
integer, parameter :: n = 4096
real :: x(n), y(n)
integer :: i
do i = 1, n
    x(i) = i
end do
call inferred(n, x, y)
do i = 1, n
    if (abs(y(i) - (4*x(i) + 10)) > 1e-3) error stop 1
end do
y = 0
call explicit(n, x, y)
do i = 1, n
    if (abs(y(i) - (8*x(i) + 10)) > 1e-3) error stop 2
end do
print *, "ok"
end program
