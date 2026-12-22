module submodule_66_other
  implicit none
  integer, parameter :: u_param = 99
  integer :: u_var = 88
end module submodule_66_other

module submodule_66_parent
  implicit none
  integer, parameter :: k = 1
  integer, parameter :: u_param = 11
  integer :: v = 10
  integer :: u_var = 22
  interface
    module subroutine sub1()
    end subroutine sub1
  end interface
contains
  integer function parent_sum() result(r)
    r = k + v + u_param + u_var
  end function parent_sum
end module submodule_66_parent

submodule (submodule_66_parent) submodule_66_child
  use submodule_66_other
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
    if (u_param /= 99) error stop 4
    if (u_var /= 88) error stop 5
    call sub2()
    if (v /= 20) error stop 6
  end subroutine sub1
end submodule submodule_66_child

submodule (submodule_66_parent:submodule_66_child) submodule_66_grandchild
  implicit none
  integer, parameter :: k = 3
  integer :: v = 30
contains
  module subroutine sub2()
    if (k /= 3) error stop 7
    if (v /= 30) error stop 8
  end subroutine sub2
end submodule submodule_66_grandchild

program submodule_66
  use submodule_66_parent
  implicit none
  call sub1()
  if (parent_sum() /= 1 + 10 + 11 + 22) error stop 10
end program submodule_66
