module scalar_inquiry_array_01_mod
! Inquiry functions whose result is a scalar, with array arguments of another
! shape than the array expression that they are used in, or of the same (#21595)
implicit none

type :: base_t
    integer :: i = 1
end type

type, extends(base_t) :: child_t
    integer :: j = 2
end type

type :: holder_t
    integer, allocatable :: a(:)
    integer, pointer :: p(:) => null()
end type

contains

    subroutine check_polymorphic(b, c, x, n)
        class(base_t), intent(in) :: b(:), c(:,:)
        real, intent(in) :: x(:)
        integer, intent(in) :: n
        logical :: l(3)
        l = x > 1.5 .and. same_type_as(b, c)
        if (any(l)) error stop 1
        l = x(1:n) > 1.5 .and. extends_type_of(c, b)
        if (any(l .neqv. [.false., .true., .true.])) error stop 2
        if (count(x > 0 .and. extends_type_of(b, c)) /= 0) error stop 3
    end subroutine

    subroutine check_dummies(a, p, x)
        integer, allocatable, intent(inout) :: a(:,:)
        integer, pointer, intent(in) :: p(:)
        real, intent(inout) :: x(:)
        if (count(x > 1.5 .and. allocated(a)) /= 2) error stop 4
        deallocate(a)
        if (count(x > 1.5 .and. allocated(a)) /= 0) error stop 5
        if (count(x > 1.5 .and. associated(p)) /= 2) error stop 6
        where (x > 1.5 .and. .not. allocated(a)) x = -x
        if (any(abs(x - [1.0, -2.0, -3.0]) > 1e-6)) error stop 7
    end subroutine

end module

program scalar_inquiry_array_01
use scalar_inquiry_array_01_mod
implicit none
real :: x(3), y(3), z(2,3)
integer, allocatable :: a(:), a2(:,:)
integer, pointer :: p(:)
integer, target :: t(5), u(5)
character(:), allocatable :: c(:)
type(holder_t) :: h
type(base_t) :: b(4)
type(child_t) :: d(2,2)
logical :: l(3), m(2,3)
integer :: n, k(6)

x = [1.0, 2.0, 3.0]
z = 1
t = 0
u = 0
n = 3
nullify(p)

! Not allocated and not associated
l = x > 1.5 .and. allocated(a)
if (any(l)) error stop 8
l = x > 1.5 .or. associated(p)
if (any(l .neqv. [.false., .true., .true.])) error stop 9

! Allocated and associated, with another size than x
allocate(a(7))
l = x(1:n) > 1.5 .and. allocated(a)
if (any(l .neqv. [.false., .true., .true.])) error stop 10
p => t
l = x > 1.5 .and. associated(p)
if (any(l .neqv. [.false., .true., .true.])) error stop 11
l = x > 1.5 .and. associated(p, t)
if (any(l .neqv. [.false., .true., .true.])) error stop 12
if (any(x > 1.5 .and. associated(p, u))) error stop 13
if (any(x > 1.5 .and. associated(p, u(1:2)))) error stop 14

! The same size as x
p => t(1:3)
l = x > 1.5 .and. associated(p)
if (any(l .neqv. [.false., .true., .true.])) error stop 22
p => t

! Rank 2, components
m = z > 0 .and. allocated(a) .and. associated(p)
if (.not. all(m)) error stop 15
if (any(x > 0 .and. allocated(h%a))) error stop 16
allocate(h%a(2))
h%p => t(1:2)
if (count(x > 0 .and. allocated(h%a) .and. associated(h%p)) /= 3) error stop 17

! Elemental functions
y = merge(x, 0.0, allocated(a))
if (any(abs(y - x) > 1e-6)) error stop 18
y = merge(x, 0.0, .not. associated(p))
if (any(abs(y) > 1e-6)) error stop 19

! The size of the elements of a character array of deferred length
allocate(character(7) :: c(4))
y = x + storage_size(c)
if (any(abs(y - [57.0, 58.0, 59.0]) > 1e-6)) error stop 20
y = max(x(1:n), real(storage_size(c)))
if (any(abs(y - 56.0) > 1e-6)) error stop 21

! Assigned to an array (#19092)
l = associated(p)
if (.not. all(l)) error stop 23
l = associated(p, t)
if (.not. all(l)) error stop 24
l = allocated(a)
if (.not. all(l)) error stop 25
k = storage_size(c)
if (any(k /= 56)) error stop 26

call check_polymorphic(b, d, x, n)
allocate(a2(4,5))
call check_dummies(a2, p, x)
end program
