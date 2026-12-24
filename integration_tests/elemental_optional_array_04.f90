! An absent optional array in an elemental reference inside other expressions
module elemental_optional_array_04_m
implicit none
contains
elemental integer function f(a, x) result(r)
    integer, intent(in), optional :: a
    integer, intent(in) :: x
    r = x
    if (present(a)) r = r + a
end function
elemental real function g(a, x) result(r)
    real, intent(in), optional :: a
    real, intent(in) :: x
    r = x
    if (present(a)) r = r + a
end function
elemental logical function l(a, x) result(r)
    integer, intent(in), optional :: a
    integer, intent(in) :: x
    r = x > 1
    if (present(a)) r = x + a > 1
end function
elemental function c(a, x) result(r)
    integer, intent(in), optional :: a
    integer, intent(in) :: x
    character(2) :: r
    r = achar(iachar('a') + x)//'z'
    if (present(a)) r(2:2) = 'y'
end function
integer function total(v)
    integer, intent(in) :: v(:)
    total = sum(v)
end function
! Sections and other expressions as arguments of the optional dummy
subroutine u(x, a, m)
    integer, intent(in) :: x(:), a(:), m(:, :)
    integer :: z(size(x)), n
    n = size(x)
    z = abs(f(a(1:n), x));               call chk(101, all(z == x+1))
    z = max(f(a(n:1:-1), x), 0);         call chk(102, all(z == x+1))
    z = mod(f(m(1, :), x), 100);         call chk(103, all(z == x+2))
    z = abs(f(m(:, 1), x));              call chk(104, all(z == x+2))
    z = -f(2*a, x);                      call chk(105, all(z == -x-2))
    call chk(106, sum(f(a(:), x)) == sum(x)+n)
    call chk(107, maxval(f(a(1:n), x)) == maxval(x)+1)
    call chk(108, any(f(a(1:n), x) > maxval(x)))
    call chk(109, dot_product(f(a(1:n), x), x) == sum(x*x)+sum(x))
    z = merge(f(a(1:n), x), 0, x > 1);   call chk(110, all(z == merge(x+1, 0, x > 1)))
    z = abs(f(a(1:n), f(a(1:n), x)));    call chk(111, all(z == x+2))
end subroutine
subroutine chk(n, ok)
    integer, intent(in) :: n
    logical, intent(in) :: ok
    if (.not. ok) then
        print *, "check", n
        error stop
    end if
end subroutine
subroutine t(x, e, a, b)
    integer, intent(in) :: x(:), e
    integer, intent(in), optional :: a(:)
    real, intent(in), optional :: b(:)
    integer :: z(size(x)), i
    real :: r(size(x))
    logical :: m(size(x))
    character(2) :: s(size(x))
    z = -f(a, x);                    call chk(1, all(z == -x-e))
    z = abs(-f(a, x));               call chk(2, all(z == x+e))
    call chk(3, .not. any(f(a, x) /= x+e))
    call chk(4, all(x+e == f(a, x)))
    call chk(5, maxval(f(a, x)) == maxval(x)+e)
    call chk(6, count(l(a, x)) == count(x+e > 1))
    m = .not. l(a, x);               call chk(7, all(m .eqv. (x+e <= 1)))
    r = real(f(a, x));               call chk(8, all(r == real(x+e)))
    r = sqrt(g(b, real(x))**2);      call chk(9, all(abs(r - x - e) < 1e-4))
    z = merge(f(a, x), 0, x > 1);    call chk(10, all(z == merge(x+e, 0, x > 1)))
    where (f(a, x) > 2+e) z = -1;    call chk(11, all((z == -1) .eqv. (x > 2)))
    call chk(12, total(f(a, x)) == sum(x) + e*size(x))
    call chk(13, total(2*f(a, x) + x) == 3*sum(x) + 2*e*size(x))
    s = c(a, x);                     call chk(14, s(1) == achar(97 + x(1))//merge('y', 'z', e > 0))
    call chk(15, size(f(a, x)) == size(x))
    call chk(16, dot_product(f(a, x), x) == sum(x*x) + e*sum(x))
    call chk(17, sum(f(a, x), mask=x > 1) == sum(x, mask=x > 1) + e*count(x > 1))
    associate (q => f(a, x))
        call chk(18, size(q) == size(x)); call chk(19, all(q == x+e))
    end associate
    do i = 1, 2
        z = f(a, x) + i
    end do
    call chk(20, all(z == x+e+2))
    z = mod(f(a, x), 100) + f(a, x); call chk(21, all(z == 2*(x+e)))
    z = f(a, (x));                   call chk(22, all(z == x+e))
    z = f(x=x, a=a);                 call chk(23, all(z == x+e))
    z = 0
    where (x > 2) z = f(a, x);       call chk(24, all(z == merge(x+e, 0, x > 2)))
end subroutine
end module
program elemental_optional_array_04
use elemental_optional_array_04_m
implicit none
integer :: x(4) = [1, 2, 3, 4], o(4) = 1
real :: ro(4) = 1
integer :: m(4, 4) = 2
call t(x, 0)
call t(x, 1, o, ro)
call t(x(4:1:-1), 0)
call u(x, o, m)
print *, "ok"
end program
