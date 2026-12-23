submodule (submodule_64_p:submodule_64_child) submodule_64_grandchild
  implicit none
  type :: tParameters
    type(tBase) :: b
  end type tParameters
  type(tParameters) :: param
contains
  module subroutine sub2()
    param%b%a = 42
    if (param%b%a /= 42) error stop 2
  end subroutine sub2
end submodule submodule_64_grandchild
