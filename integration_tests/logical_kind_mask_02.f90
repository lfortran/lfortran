program logical_kind_mask_02
! `parity` of a non-default logical kind mask has the kind of the mask
implicit none
real :: y(5), y2(2, 3)
logical(1) :: m1(5)
logical(2) :: m2(2, 3)
logical(8) :: m8(5), m8_2(2, 3)
logical(1) :: p1
logical(8) :: p8(3)

y = [-3.0, 1.5, -2.0, 4.25, 0.5]
y2 = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [2, 3])
m1 = y > 0
m8 = y > 0
m2 = y2 > 2.5
m8_2 = y2 > 2.5

if (kind(parity(m1)) /= 1) error stop
if (kind(parity(m8)) /= 8) error stop
if (kind(parity(m2, dim=1)) /= 2) error stop
if (.not. parity(m1)) error stop
if (.not. parity(m8)) error stop
if (parity(m1(1:4))) error stop
p1 = parity(m1)
if (.not. p1) error stop
if (any(parity(m2, dim=1) .neqv. [.false., .false., .false.])) error stop
if (any(parity(m2, dim=2) .neqv. [.false., .false.])) error stop
p8 = parity(m8_2, dim=1)
if (any(p8 .neqv. [.false., .false., .false.])) error stop
if (any(parity(m8_2(:, 1:2), dim=2) .neqv. [.true., .true.])) error stop

print *, "ok"
end program
