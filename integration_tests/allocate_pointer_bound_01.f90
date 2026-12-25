module allocate_pointer_bound_01_m
! The bounds of an ALLOCATE statement read the target of a pointer when the
! statement is executed, not on entry to the procedure, also under --fast.
implicit none
type :: basis
    integer :: n = 3
end type
type :: holder
    type(basis), pointer :: b => null()
end type
contains

subroutine pointer_dummy(p, s)
    type(basis), pointer, intent(in) :: p
    real, intent(out) :: s
    real, allocatable :: a(:)
    p%n = p%n + 9000
    allocate(a(p%n))
    a = 1
    s = sum(a) + size(a)
end subroutine

subroutine pointer_component(h, s)
    type(holder), intent(in) :: h
    real, intent(out) :: s
    real, allocatable :: a(:)
    h%b%n = h%b%n + 9000
    allocate(a(h%b%n))
    a = 1
    s = sum(a) + size(a)
end subroutine

subroutine integer_pointer(p, s)
    integer, pointer, intent(in) :: p
    real, intent(out) :: s
    real, allocatable :: a(:,:)
    p = p + 9000
    allocate(a(0:p, 2))
    a = 1
    s = sum(a) + size(a)
end subroutine

subroutine lower_bound(p, s)
    integer, pointer, intent(in) :: p
    real, intent(out) :: s
    real, allocatable :: a(:)
    p = p - 9000
    allocate(a(p:9))
    a = 1
    s = sum(a) + size(a)
end subroutine

subroutine array_pointer(p, m, s)
    integer, pointer, intent(in) :: p(:)
    integer, intent(in) :: m
    real, intent(out) :: s
    real, allocatable :: a(:)
    p = p + 3000
    allocate(a(p(1) + p(2) + p(3) + size(p) + m))
    a = 1
    s = sum(a) + size(a)
end subroutine

end module

program allocate_pointer_bound_01
use allocate_pointer_bound_01_m
implicit none
type(basis), target :: b
type(basis), pointer :: p
type(holder) :: h
integer, target :: n, v(3)
integer, pointer :: pn, pv(:)
real :: s
p => b
call pointer_dummy(p, s)
print *, s
if (abs(s - 2*9003) > 0.5) error stop
b%n = 7
h%b => b
call pointer_component(h, s)
print *, s
if (abs(s - 2*9007) > 0.5) error stop
n = 9
pn => n
call integer_pointer(pn, s)
print *, s
if (abs(s - 4*9010) > 0.5) error stop
n = 9
call lower_bound(pn, s)
print *, s
if (abs(s - 2*9001) > 0.5) error stop
v = [1, 2, 3]
pv => v
call array_pointer(pv, 4, s)
print *, s
if (abs(s - 2*9013) > 0.5) error stop
end program
