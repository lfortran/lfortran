submodule (submodule_68_m1:shared_name) g
  implicit none
contains
  module subroutine sub1()
    integer :: r
    r = tbl_m1%val
    call helper(r)
    if (r /= 110) error stop 1
  end subroutine
end submodule
