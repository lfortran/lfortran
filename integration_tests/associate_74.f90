module associate_74_mod
implicit none
integer :: i1(4), i2(4)
real(8) :: r1(4), r2(4)
equivalence (i1, i2), (r1, r2)

contains

subroutine check_integer()
type :: base_t
    integer :: c(4)
end type
type, extends(base_t) :: t
    integer :: d(4)
    integer, allocatable :: al(:)
end type
integer :: x(4), n, expected(4), a(4), b(4,2)
integer, allocatable :: al(:)
type(t) :: s, sa(2)
allocate(al(4), s%al(4))
x = [4, -7, 9, 2]
n = 3
expected = [10, 31, -17, 16]

a = x
associate (w => a(4:1:-1))
    w = 1 + n*(a + 1)
end associate
if (any(a /= expected)) error stop 1
a = x
associate (w => a)
    w = 1 + n*(a(4:1:-1) + 1)
end associate
if (any(a /= expected)) error stop 2
a = x
associate (w => a)
    a = 1 + n*(w(4:1:-1) + 1)
end associate
if (any(a /= expected)) error stop 3
a = x
associate (w => a, v => a(4:1:-1))
    w = 1 + n*(v + 1)
end associate
if (any(a /= expected)) error stop 4
a = x
associate (v => a)
    associate (w => v(4:1:-1))
        w = 1 + n*(a + 1)
    end associate
end associate
if (any(a /= expected)) error stop 5
a = x
associate (w => a(2:4))
    w = 1 + n*(a(1:3) + 1)
end associate
if (any(a /= [4, 16, -17, 31])) error stop 6
! An element of the selector
a = x
associate (w => a)
    w = n*(w + a(1))
end associate
if (any(a /= [24, -9, 39, 18])) error stop 7
al = x
associate (w => al(4:1:-1))
    w = 1 + n*(al + 1)
end associate
if (any(al /= expected)) error stop 8
al = x
associate (w => al(4:1:-1))
    al = 1 + n*(w + 1)
end associate
if (any(al /= expected)) error stop 9
s%al = x
associate (w => s%al(4:1:-1))
    s%al = 1 + n*(w + 1)
end associate
if (any(s%al /= expected)) error stop 10
b(:,1) = 0
b(:,2) = x
associate (w => b)
    w(:,1:2) = 1 + n*(b(4:1:-1,1:2) + 1)
end associate
if (any(b(:,1) /= 4)) error stop 11
if (any(b(:,2) /= expected)) error stop 12
! Components
s%c = x
associate (w => s%c(4:1:-1))
    w = 1 + n*(s%c + 1)
end associate
if (any(s%c /= expected)) error stop 13
s%c = x
associate (w => s%base_t)
    w%c = 1 + n*(s%c(4:1:-1) + 1)
end associate
if (any(s%c /= expected)) error stop 14
s%c = x
associate (w => s%c)
    w = n*(w + s%c(1))
end associate
if (any(s%c /= [24, -9, 39, 18])) error stop 15
s%al = x
associate (w => s%al(4:1:-1))
    w = 1 + n*(s%al + 1)
end associate
if (any(s%al /= expected)) error stop 16
sa(2)%c = x
associate (w => sa(2)%c)
    w = 1 + n*(sa(2)%c(4:1:-1) + 1)
end associate
if (any(sa(2)%c /= expected)) error stop 17
s%c = x
call polymorphic(s)
if (any(s%c /= expected)) error stop 18
! Another component
s%c = x
s%d = 1
associate (w => s%c)
    w = w + n*s%d
end associate
if (any(s%c /= [7, -4, 12, 5])) error stop 19

contains

    subroutine polymorphic(o)
    class(base_t), intent(inout) :: o
    associate (w => o%c(4:1:-1))
        w = 1 + n*(o%c + 1)
    end associate
    end subroutine

end subroutine

subroutine check_real()
type :: base_t
    real(8) :: c(4)
end type
type, extends(base_t) :: t
    real(8) :: d(4)
    real(8), allocatable :: al(:)
end type
real(8) :: x(4), n, expected(4), a(4), b(4,2)
real(8), allocatable :: al(:)
type(t) :: s, sa(2)
allocate(al(4), s%al(4))
x = [4, -7, 9, 2]
n = 3
expected = [10, 31, -17, 16]

a = x
associate (w => a(4:1:-1))
    w = 1 + n*(a + 1)
end associate
if (any(a /= expected)) error stop 20
a = x
associate (w => a)
    w = 1 + n*(a(4:1:-1) + 1)
end associate
if (any(a /= expected)) error stop 21
a = x
associate (w => a)
    a = 1 + n*(w(4:1:-1) + 1)
end associate
if (any(a /= expected)) error stop 22
a = x
associate (w => a, v => a(4:1:-1))
    w = 1 + n*(v + 1)
end associate
if (any(a /= expected)) error stop 23
a = x
associate (v => a)
    associate (w => v(4:1:-1))
        w = 1 + n*(a + 1)
    end associate
end associate
if (any(a /= expected)) error stop 24
a = x
associate (w => a(2:4))
    w = 1 + n*(a(1:3) + 1)
end associate
if (any(a /= [4, 16, -17, 31])) error stop 25
! An element of the selector
a = x
associate (w => a)
    w = n*(w + a(1))
end associate
if (any(a /= [24, -9, 39, 18])) error stop 26
al = x
associate (w => al(4:1:-1))
    w = 1 + n*(al + 1)
end associate
if (any(al /= expected)) error stop 27
al = x
associate (w => al(4:1:-1))
    al = 1 + n*(w + 1)
end associate
if (any(al /= expected)) error stop 28
s%al = x
associate (w => s%al(4:1:-1))
    s%al = 1 + n*(w + 1)
end associate
if (any(s%al /= expected)) error stop 29
b(:,1) = 0
b(:,2) = x
associate (w => b)
    w(:,1:2) = 1 + n*(b(4:1:-1,1:2) + 1)
end associate
if (any(b(:,1) /= 4)) error stop 30
if (any(b(:,2) /= expected)) error stop 31
! Components
s%c = x
associate (w => s%c(4:1:-1))
    w = 1 + n*(s%c + 1)
end associate
if (any(s%c /= expected)) error stop 32
s%c = x
associate (w => s%base_t)
    w%c = 1 + n*(s%c(4:1:-1) + 1)
end associate
if (any(s%c /= expected)) error stop 33
s%c = x
associate (w => s%c)
    w = n*(w + s%c(1))
end associate
if (any(s%c /= [24, -9, 39, 18])) error stop 34
s%al = x
associate (w => s%al(4:1:-1))
    w = 1 + n*(s%al + 1)
end associate
if (any(s%al /= expected)) error stop 35
sa(2)%c = x
associate (w => sa(2)%c)
    w = 1 + n*(sa(2)%c(4:1:-1) + 1)
end associate
if (any(sa(2)%c /= expected)) error stop 36
s%c = x
call polymorphic(s)
if (any(s%c /= expected)) error stop 37
! Another component
s%c = x
s%d = 1
associate (w => s%c)
    w = w + n*s%d
end associate
if (any(s%c /= [7, -4, 12, 5])) error stop 38

contains

    subroutine polymorphic(o)
    class(base_t), intent(inout) :: o
    associate (w => o%c(4:1:-1))
        w = 1 + n*(o%c + 1)
    end associate
    end subroutine

end subroutine

end module

program associate_74
! The value of an array assignment is evaluated before the target is defined,
! also if it reads the storage of the target through the selector of an
! ASSOCIATE construct or an EQUIVALENCE object of a module. Each expected value
! is computed by hand from x = [4, -7, 9, 2], e.g. 1 + 3*(x(4:1:-1) + 1) =
! [10, 31, -17, 16]. GFortran 16 gets most of these assignments wrong.
use associate_74_mod
implicit none
call check_integer()
call check_real()
i2 = [4, -7, 9, 2]
i1 = 1 + 3*(i2(4:1:-1) + 1)
if (any(i1 /= [10, 31, -17, 16])) error stop 39
i1 = [4, -7, 9, 2]
i2 = 1 + 3*(i1(4:1:-1) + 1)
if (any(i1 /= [10, 31, -17, 16])) error stop 40
r2 = [4, -7, 9, 2]
r1 = 1 + 3*(r2(4:1:-1) + 1)
if (any(r1 /= [10, 31, -17, 16])) error stop 41
r1 = [4, -7, 9, 2]
r2 = 1 + 3*(r1(4:1:-1) + 1)
if (any(r1 /= [10, 31, -17, 16])) error stop 42
end program
