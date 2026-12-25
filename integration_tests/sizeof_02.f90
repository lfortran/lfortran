program sizeof_02
! sizeof (a GNU extension) of arrays whose shape is only known at run time
implicit none
type :: node
    real(8), pointer :: p(:) => null()
    integer, pointer :: q(:,:) => null()
end type
type :: pair
    integer :: i
    real :: x
end type
type(node), pointer :: n
integer, allocatable :: b(:)
integer :: f(3, 2), calls
type(pair), allocatable :: t(:)
character(3), allocatable :: c(:)

allocate(b(5), t(4), c(6), n)
allocate(n%p(10), n%q(3, 4))
b = 0
f = 0
c = "abc"

if (kind(sizeof(b)) /= 8) error stop 1
if (sizeof(b) /= 20) error stop 2
if (sizeof(f) /= 24) error stop 3
if (sizeof(t) /= 32) error stop 4
if (sizeof(c) /= 18) error stop 5
if (sizeof(n%p) /= 80) error stop 6
if (sizeof(n%q) /= 48) error stop 7
if (sizeof(b(2:4)) /= 12) error stop 8
if (sizeof(b(1:5:2)) /= 12) error stop 9
if (sizeof(b(1)) /= 4) error stop 10
if (sizeof(n%q(:, 2)) /= 12) error stop 11
if (sizeof(b(3:2)) /= 0) error stop 12

deallocate(b)
allocate(b(0))
if (sizeof(b) /= 0) error stop 13

deallocate(n%p)
if (total(n) /= 48) error stop 14
allocate(n%p(-3:3))
if (total(n) /= 56 + 48) error stop 15
call shapes(f, f, 3, 2)
calls = 0
if (sizeof(values(7)) /= 56) error stop 16
if (calls > 1) error stop 17
deallocate(n%p, n%q)
deallocate(n)
print *, "ok"

contains

    integer(8) function total(x)
    type(node), pointer, intent(in) :: x
    total = 0
    if (associated(x%p)) total = total + sizeof(x%p)
    if (associated(x%q)) total = total + sizeof(x%q)
    end function

    subroutine shapes(x, y, m, k)
    integer, intent(in) :: m, k
    integer, intent(in) :: x(:,:), y(m, k)
    real(8) :: a(m, 0:k)
    complex :: z(m)
    a = 1
    z = 1
    if (sizeof(x) /= 24) error stop 21
    if (sizeof(y) /= 24) error stop 22
    if (sizeof(a) /= 72) error stop 23
    if (sizeof(z) /= 24) error stop 24
    if (sizeof(a + 1) /= 72) error stop 25
    if (sizeof(reshape([1, 2, 3, 4], [k, 2])) /= 16) error stop 26
    end subroutine

    function values(m) result(r)
    integer, intent(in) :: m
    real(8) :: r(m)
    calls = calls + 1
    r = 0
    end function

end program
