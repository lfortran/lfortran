program file_unit_pointer_01
! The unit of READ and WRITE is a pointer, an allocatable or an equivalenced
! variable.
implicit none
integer, target :: t
integer, pointer :: p
integer(8), pointer :: q
integer, allocatable :: v
integer :: opts(3), u
equivalence (u, opts(2))
integer :: a(3), i

p => t
p = 27
open(p, status="scratch", form="formatted")
write(p, "(3i4)") 1, 2, 3
write(p, *) 4, 5, 6
rewind(p)
read(p, "(3i4)") a
if (any(a /= [1, 2, 3])) error stop
read(p, *) (a(i), i = 1, 3)
if (any(a /= [4, 5, 6])) error stop
rewind(p)
read(p, *)
read(p, *) a
if (any(a /= [4, 5, 6])) error stop
close(p)

allocate(q)
q = 28
open(q, status="scratch", form="formatted")
write(q, *) 10, 11, 12
rewind(q)
read(q, *) a
if (any(a /= [10, 11, 12])) error stop
close(q)
deallocate(q)

allocate(v, source=30)
open(v, status="scratch", form="formatted")
write(v, *) 13, 14, 15
rewind(v)
read(v, *) a
if (any(a /= [13, 14, 15])) error stop
close(v)

opts = 0
u = 29
if (opts(2) /= 29) error stop
open(u, status="scratch", form="unformatted")
write(u) (2*i, i = 1, 3)
rewind(u)
read(u) (a(i), i = 1, 3)
if (any(a /= [2, 4, 6])) error stop
close(u)
end program
