program common_string_pointer_01
! A common block starts as zeros. A character pointer in it gets its length when
! it is allocated.
implicit none
integer :: i
character(4), pointer :: r, s
character(6), pointer :: d
character(4), target :: t = "targ"
common /strings/ i, r, s
common /initial/ d

allocate(r)
r = "common"
if (len(r) /= 4) error stop 1
if (r // "|" /= "comm|") error stop 2
call other_unit()
if (r // "|" /= "oth |") error stop 3

deallocate(r)
nullify(r)
allocate(r, s)
r = "one more"
s = "2"
if (r // s // "|" /= "one 2   |") error stop 4
deallocate(r, s)
r => null()
allocate(r, source=t)
if (r // "|" /= "targ|") error stop 5
deallocate(r)
allocate(r, mold=t)
r = "molded"
if (r // "|" /= "mold|") error stop 6
call renew(r)
if (r // "|" /= "rene|") error stop 7
print *, i, r

if (associated(d)) error stop 8
allocate(d)
d = "block data"
if (d // "|" /= "block |") error stop 9
deallocate(d, r)
contains
    subroutine renew(p)
    character(*), pointer, intent(inout) :: p
    deallocate(p)
    allocate(p)
    p = "renewed"
    end subroutine
end program

subroutine other_unit()
implicit none
integer :: n
character(4), pointer :: x, y
common /strings/ n, x, y
if (x // "|" /= "comm|") error stop 10
deallocate(x)
allocate(x)
x = "oth"
n = 5
end subroutine

block data
implicit none
character(6), pointer :: d
common /initial/ d
data d /null()/
end block data
