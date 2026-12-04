module pdt_29_m
! The final subroutines of a parameterized derived type: the one that
! applies to an object is chosen by its kind type parameter values and
! rank (7.5.6.2).
implicit none
integer :: n4 = 0, n8 = 0, n4_1 = 0
type :: t(k)
    integer, kind :: k
    real(k) :: x
contains
    final :: fin4, fin8, fin4_1
end type
contains
subroutine fin4(a)
    type(t(4)), intent(inout) :: a
    n4 = n4 + 1
end subroutine
subroutine fin8(a)
    type(t(8)), intent(inout) :: a
    n8 = n8 + 1
end subroutine
subroutine fin4_1(a)
    type(t(4)), intent(inout) :: a(:)
    n4_1 = n4_1 + 1
end subroutine
subroutine sub()
    type(t(4)) :: a
    type(t(8)) :: b
    a%x = 1
    b%x = 2
end subroutine
subroutine sub_alloc()
    type(t(8)), allocatable :: b
    type(t(4)), allocatable :: c(:)
    allocate(b, c(3))
    deallocate(b, c)
end subroutine
end module

program pdt_29
use pdt_29_m
implicit none
call sub()
if (n4 /= 1) error stop 1
if (n8 /= 1) error stop 2
if (n4_1 /= 0) error stop 3
call sub_alloc()
if (n4 /= 1) error stop 4
if (n8 /= 2) error stop 5
if (n4_1 /= 1) error stop 6
print *, n4, n8, n4_1
end program
