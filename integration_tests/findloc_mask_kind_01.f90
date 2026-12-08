program findloc_mask_kind_01
! findloc with a mask whose logical kind is not the default kind
implicit none
integer, parameter :: a8(4) = [2, 2, 2, 1]
logical(8), parameter :: mask8(4) = [.true._8, .false._8, .true._8, .true._8]
integer, parameter :: p8(1) = findloc(a8, 2, mask=mask8)
integer, parameter :: q8 = findloc(a8, 2, dim=1, mask=mask8, back=.true.)
integer, parameter :: r8(1) = findloc(a8, 2, mask=mask8, back=.true.)
integer :: a(2, 3), p(2), col(3), row(2), v(4), loc
logical(8) :: m8(2, 3), s8, mv8(4)
logical(1) :: m1(2, 3)
logical(2) :: m2(4)

a = reshape([1, 2, 3, 2, 5, 6], [2, 3])
! column-major: the first 2 is at (2, 1) and is masked out; the match is (2, 2)
m8 = reshape([.true._8, .false._8, .true._8, .true._8, .true._8, .true._8], [2, 3])
p = findloc(a, 2, mask=m8)
if (any(p /= [2, 2])) error stop 1
p = findloc(a, 2, mask=m8, back=.true.)
if (any(p /= [2, 2])) error stop 2
s8 = .true._8
p = findloc(a, 2, mask=s8)
if (any(p /= [2, 1])) error stop 3
s8 = .false._8
p = findloc(a, 2, mask=s8)
if (any(p /= [0, 0])) error stop 4
col = findloc(a, 2, dim=1, mask=m8)
if (any(col /= [0, 2, 0])) error stop 5
col = findloc(a, 2, dim=1, mask=m8, back=.true.)
if (any(col /= [0, 2, 0])) error stop 6

m1 = reshape([.true._1, .false._1, .true._1, .true._1, .true._1, .true._1], [2, 3])
p = findloc(a, 2, mask=m1)
if (any(p /= [2, 2])) error stop 7
row = findloc(a, 2, dim=2, mask=m1)
if (any(row /= [0, 2])) error stop 8

v = [2, 2, 2, 1]
mv8 = [.true._8, .false._8, .true._8, .true._8]
if (any(findloc(v, 2, mask=mv8) /= [1])) error stop 9
if (any(findloc(v, 2, mask=mv8, back=.true.) /= [3])) error stop 10
loc = findloc(v, 2, dim=1, mask=mv8)
if (loc /= 1) error stop 11
loc = findloc(v, 2, dim=1, mask=mv8, back=.true.)
if (loc /= 3) error stop 12

m2 = [.false._2, .true._2, .true._2, .false._2]
if (any(findloc(v, 2, mask=m2) /= [2])) error stop 13
if (findloc(v, 2, dim=1, mask=m2, back=.true.) /= 3) error stop 14

! The same mask kinds fold in a constant expression
if (p8(1) /= 1) error stop 15
if (q8 /= 3) error stop 16
if (r8(1) /= 3) error stop 17

print *, "ok"
end program
