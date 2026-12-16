! A pointer each iteration of a do concurrent defines the target of before
! it references it is a temporary of the iteration: nothing after the loop
! reads it, and the device keeps it as a local of each thread.
module gpu_pointer_temporary_01_m
implicit none
type :: pt
    real :: x, y
end type
contains
    subroutine scalar_temp(n, a, b)
        integer, intent(in) :: n
        real, intent(in) :: a(n)
        real, intent(out) :: b(n)
        integer :: i
        real, target :: tt
        real, pointer :: t
        t => tt
        do concurrent (i = 1:n)
            t = a(i) * 2.0
            b(i) = t + 1.0
        end do
    end subroutine

    subroutine derived_temp(n, a, b)
        integer, intent(in) :: n
        real, intent(in) :: a(n)
        real, intent(out) :: b(n)
        integer :: i
        type(pt), target :: tt
        type(pt), pointer :: t
        t => tt
        do concurrent (i = 1:n)
            t%x = a(i) * 2.0
            t%y = 1.0
            b(i) = t%x + t%y
        end do
    end subroutine
end module

program gpu_pointer_temporary_01
use gpu_pointer_temporary_01_m
implicit none
integer, parameter :: n = 4096
integer :: i
real :: a(n), b(n)
real, target :: pp
real, pointer :: p
do i = 1, n
    a(i) = i
end do
p => pp
do concurrent (i = 1:n)
    p = a(i) * 3.0
    b(i) = p + 1.0
end do
do i = 1, n
    if (abs(b(i) - (3.0*i + 1.0)) > 1e-3) error stop 1
end do
b = 0
call scalar_temp(n, a, b)
do i = 1, n
    if (abs(b(i) - (2.0*i + 1.0)) > 1e-3) error stop 2
end do
b = 0
call derived_temp(n, a, b)
do i = 1, n
    if (abs(b(i) - (2.0*i + 1.0)) > 1e-3) error stop 3
end do
print *, "ok"
end program
