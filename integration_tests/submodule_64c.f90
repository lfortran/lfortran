submodule (submodule_64_p) submodule_64_child
  implicit none
  type :: tParameters
    integer :: x
  end type tParameters
  type(tParameters) :: param
  interface
    module subroutine sub2()
    end subroutine sub2
  end interface
contains
  module subroutine sub1()
    param%x = 10
    call sub2()
    if (param%x /= 10) error stop 1
  end subroutine sub1
end submodule submodule_64_child
