submodule (submodule_65_p) submodule_65_child
  implicit none
  integer, parameter :: k = 2
  integer :: v = 20
  interface
    module subroutine sub2()
    end subroutine sub2
  end interface
contains
  module subroutine sub1()
    if (k /= 2) error stop 1
    if (v /= 20) error stop 2
    call sub2()
    if (v /= 20) error stop 4
  end subroutine sub1
end submodule submodule_65_child
