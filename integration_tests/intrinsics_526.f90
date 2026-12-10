program intrinsics_526
! trailz and leadz return a default integer whatever the kind of the argument
! (F2018 16.9.109, 16.9.193). A variable argument takes the runtime path; the
! existing tests pass literals, which are folded at compile time instead.
implicit none
integer(8) :: x8
integer(4) :: x4

x8 = 8_8
if (trailz(x8) /= 3) error stop
if (leadz(x8) /= 60) error stop
if (kind(trailz(x8)) /= 4) error stop
if (kind(leadz(x8)) /= 4) error stop

x8 = 0_8
if (trailz(x8) /= 64) error stop
if (leadz(x8) /= 64) error stop

x8 = -1_8
if (leadz(x8) /= 0) error stop
if (kind(leadz(x8)) /= 4) error stop

x4 = 8_4
if (trailz(x4) /= 3) error stop
if (leadz(x4) /= 28) error stop
if (kind(trailz(x4)) /= 4) error stop
if (kind(leadz(x4)) /= 4) error stop

x4 = 0_4
if (trailz(x4) /= 32) error stop
if (leadz(x4) /= 32) error stop

! Folded at compile time, the count must still be taken in the kind of the
! argument even though the result is a default integer.
if (trailz(0_8) /= 64) error stop
if (leadz(0_8) /= 64) error stop
if (trailz(0_4) /= 32) error stop
if (leadz(0_4) /= 32) error stop
if (trailz(8_8) /= 3) error stop
if (leadz(8_8) /= 60) error stop
if (kind(trailz(0_8)) /= 4) error stop
if (kind(leadz(0_8)) /= 4) error stop

print *, "ok"
end program
