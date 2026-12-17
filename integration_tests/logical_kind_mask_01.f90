program logical_kind_mask_01
! `mask=` (and `back=`) of a non-default logical kind in array reductions
implicit none
real :: y(5), y2(2, 3)
integer :: iy(5)
logical(1) :: m1(5), b1
logical(2) :: m2(5)
logical(4) :: m4(5)
logical(8) :: m8(5), m8_2(2, 3)
integer :: loc1(1)

y = [-3.0, 1.5, -2.0, 4.25, 0.5]
y2 = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [2, 3])
iy = [1, 2, 4, 8, 16]
m1 = y > 0
m2 = y > 0
m4 = y > 0
m8 = y > 0
m8_2 = y2 > 2.5
b1 = .true.

! maxval, minval, sum, product, iany, iall, iparity
if (maxval(y, mask=m1) /= 4.25) error stop
if (maxval(y, mask=m4) /= 4.25) error stop
if (maxval(y, mask=m8) /= 4.25) error stop
if (minval(y, mask=m2) /= 0.5) error stop
if (sum(y, mask=m8) /= 6.25) error stop
if (product(y, mask=m1) /= 3.1875) error stop
if (sum(y, dim=1, mask=m2) /= 6.25) error stop
if (any(maxval(y2, dim=2, mask=m8_2) /= [5.0, 6.0])) error stop
if (sum(y, mask=m1(1)) /= 0.0) error stop
if (iany(iy, mask=m1) /= 26) error stop
if (iall(iy, mask=m2) /= 0) error stop
if (iparity(iy, mask=m8) /= 26) error stop

! maxloc, minloc
loc1 = maxloc(y, mask=m1)
if (loc1(1) /= 4) error stop
loc1 = minloc(y, mask=m2)
if (loc1(1) /= 5) error stop
loc1 = maxloc(y, mask=m8, back=b1)
if (loc1(1) /= 4) error stop
loc1 = maxloc(y, mask=m1(2))
if (loc1(1) /= 4) error stop
if (any(minloc(y2, dim=2, mask=m8_2) /= [2, 2])) error stop

! findloc
loc1 = findloc(y, 1.5, mask=m1)
if (loc1(1) /= 2) error stop
loc1 = findloc(y, -3.0, mask=m2)
if (loc1(1) /= 0) error stop
loc1 = findloc(y, 0.5, mask=m4, back=b1)
if (loc1(1) /= 5) error stop
if (any(findloc(y2, 3.0, dim=1, mask=m8_2) /= [0, 1, 0])) error stop
if (findloc(y, 4.25, dim=1, mask=m8, back=b1) /= 4) error stop

print *, "ok"
end program
