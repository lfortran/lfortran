! An optional dummy that is not present, passed as MASK= to FINDLOC, makes
! FINDLOC act as if MASK were absent (F2018 15.5.2.13).
!
! This test is not labelled `gfortran`: GFortran 15 crashes in FINDLOC when
! the optional MASK is absent.
module optional_mask_02_m
implicit none
contains
integer function find9(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  integer :: k(1)
  k = findloc(xs, 9.0, mask=keep)
  find9 = k(1)
end function
integer function find9_dim(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  find9_dim = findloc(xs, 9.0, dim=1, mask=keep)
end function
end module

program optional_mask_02
use optional_mask_02_m
implicit none
real :: v(4)
v = [3.0, 9.0, 1.0, 5.0]
if (find9(v) /= 2) error stop 1
if (find9(v, [.true., .false., .true., .true.]) /= 0) error stop 2
if (find9(v, [.true., .true., .true., .true.]) /= 2) error stop 3
if (find9_dim(v) /= 2) error stop 4
if (find9_dim(v, [.true., .false., .true., .true.]) /= 0) error stop 5
print *, "OK"
end program
