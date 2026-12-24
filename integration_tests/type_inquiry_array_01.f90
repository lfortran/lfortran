program type_inquiry_array_01
! Inquiry functions with an array argument are scalars. They can be used with
! arrays of any other shape (#21566)
implicit none
real :: a(0:7), b(2,3), x(3)
real(8) :: d(4)
integer :: k(5), n
logical :: l(3), m(2,3)

a = 1
b = 2
d = 3
k = 4
x = [1.0, 2.0, 3.0]
n = 3

! Array sections with a different shape
if (.not. any(abs(x(1:n) - 1.0) > tiny(a))) error stop 1
l = x(1:n) > epsilon(a)
if (.not. all(l)) error stop 2
l = x(1:n) < huge(b)
if (.not. all(l)) error stop 3
l = abs(x(1:n) - 2.0) < epsilon(d)
if (any(l .neqv. [.false., .true., .false.])) error stop 4
if (count(x(1:n) < radix(a)) /= 1) error stop 5
if (count(x(n:1:-1) > digits(k)) /= 0) error stop 6
if (count(x(1:n) < maxexponent(d)) /= 3) error stop 7
if (count(x(1:n) > minexponent(d)) /= 3) error stop 8
if (count(x(1:n) < precision(b)) /= 3) error stop 9
if (count(x(1:n) < range(k)) /= 3) error stop 10
if (count(x(1:n) < kind(d)) /= 3) error stop 11
if (count(x(1:n) < storage_size(a)) /= 3) error stop 12

! Rank 2
if (count(b(:, 1:n) > tiny(a)) /= 6) error stop 13
m = b(:, 1:n) - 2.0 < epsilon(x)
if (.not. all(m)) error stop 14

! An expression as the argument, and an assignment
if (count(x(1:n) > tiny(a + 1)) /= 3) error stop 15
x(1:n) = x(1:n) + rank(b)
if (any(abs(x - [3.0, 4.0, 5.0]) > epsilon(a))) error stop 16

call assumed(a, b, x, n)

contains

    subroutine assumed(p, q, y, n)
        real, intent(in) :: p(:), q(:,:)
        real, intent(inout) :: y(:)
        integer, intent(in) :: n
        logical :: c(n)
        if (count(y(1:n) > tiny(p)) /= 3) error stop 17
        if (count(y(1:n) > rank(q)) /= 3) error stop 18
        c = y(1:n) > 3.5 .and. is_contiguous(p)
        if (any(c .neqv. [.false., .true., .true.])) error stop 19
        where (y(1:n) > rank(p) + 2.5) y(1:n) = epsilon(q)
        if (count(y < 1) /= 2) error stop 20
    end subroutine

end program
