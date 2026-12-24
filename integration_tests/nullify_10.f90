module nullify_10_mod
implicit none
type :: node
    character(6), pointer :: label => null()
    character(:), pointer :: text => null()
end type
character(4), pointer :: shared => null()
contains
    subroutine renew(p)
    character(*), pointer, intent(inout) :: p
    nullify(p)
    allocate(p)
    p = "abcdefgh"
    end subroutine

    subroutine automatic(n)
    ! The length is the value that n has on entry
    integer, intent(inout) :: n
    character(n), pointer :: p
    allocate(p)
    deallocate(p)
    nullify(p)
    n = 99
    allocate(p)
    p = "abcdefgh"
    if (len(p) /= 3) error stop 10
    if (p /= "abc") error stop 11
    deallocate(p)
    end subroutine

    subroutine saved(first)
    logical, intent(in) :: first
    character(5), pointer, save :: s => null()
    if (first) then
        nullify(s)
        allocate(s)
        s = "first call"
    else
        if (len(s) /= 5) error stop 15
        if (s /= "first") error stop 16
        deallocate(s)
        allocate(s)
        s = "2nd"
        if (s // "|" /= "2nd  |") error stop 17
        deallocate(s)
    end if
    end subroutine
end module

program nullify_10
! A character pointer keeps its length when it is nullified, unless the length
! is deferred
use nullify_10_mod
implicit none
character(8), pointer :: a, b, v(:)
type(node) :: x
type(node), pointer :: y
integer :: n

nullify(a, v)
allocate(a, v(2))
a = "hour"
v = "minute"
if (len(v) /= 8) error stop 18
if (v(1) // v(2) // "|" /= "minute  minute  |") error stop 19
deallocate(v)
if (len(a) /= 8) error stop 1
if (a // "|" /= "hour    |") error stop 2

! The other pointer keeps the target
b => a
nullify(a)
if (associated(a)) error stop 3
if (b // "|" /= "hour    |") error stop 4
allocate(a, source=b)
if (a // "|" /= "hour    |") error stop 5
deallocate(a)

! Components, also through a pointer and in a module variable
nullify(x%label)
allocate(x%label)
x%label = "ABCDEFGH"
if (x%label // "|" /= "ABCDEF|") error stop 6
allocate(y)
nullify(y%label, y%text)
allocate(y%label)
y%label = x%label(2:3)
if (y%label // "|" /= "BC    |") error stop 7
allocate(character(3) :: y%text)
y%text = "ABCDEFGH"
if (len(y%text) /= 3) error stop 8
if (y%text /= "ABC") error stop 9
nullify(shared)
allocate(shared)
shared = "module"
if (shared // "|" /= "modu|") error stop 12

n = 3
call automatic(n)
call saved(.true.)
call saved(.false.)
call renew(a)
if (len(a) /= 8) error stop 13
if (a // "|" /= "abcdefgh|") error stop 14
print *, a, b, x%label, y%label, y%text, shared
deallocate(a, b, x%label, y%label, y%text, shared)
deallocate(y)
end program
