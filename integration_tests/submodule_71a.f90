program submodule_71
  use submodule_71_m
  implicit none
  integer :: r1, r2, rg
  call s1(r1)
  call s2(r2)
  call grand_sub(rg)
  if (r1 /= 11) error stop 1
  if (r2 /= 22) error stop 2
  if (rg /= 110) error stop 3
end program
