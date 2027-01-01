submodule (submodule_68_m2:shared_name) g
  implicit none
contains
  module subroutine sub2()
    integer :: r
    r = tbl_m2%val
    call helper(r)
    if (r /= 220) error stop 2
  end subroutine
end submodule
