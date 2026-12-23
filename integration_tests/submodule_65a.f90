program submodule_65a
  use submodule_65_p
  implicit none
  call sub1()
  if (parent_sum() /= 1 + 10) error stop 10
end program submodule_65a
