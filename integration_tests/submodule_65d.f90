submodule (submodule_65_p:submodule_65_child) submodule_65_grandchild
  implicit none
  integer, parameter :: k = 3
  integer :: v = 30
contains
  module subroutine sub2()
    if (k /= 3) error stop 5
    if (v /= 30) error stop 6
  end subroutine sub2
end submodule submodule_65_grandchild
