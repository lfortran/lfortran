module submodule_67_parent
  implicit none
  type :: tBase
    integer :: a
  end type tBase
  type :: tParameters
    integer :: base_val
  end type tParameters
  type(tParameters) :: param
  interface
    module subroutine sub1(arg)
      type(tParameters), intent(in) :: arg
    end subroutine sub1
  end interface
contains
  subroutine init_parent()
    param%base_val = 7
  end subroutine init_parent
  integer function helper() result(r)
    r = 100
  end function helper
  integer function get_parent_val() result(r)
    r = param%base_val + helper()
  end function get_parent_val
end module submodule_67_parent

submodule (submodule_67_parent) submodule_67_child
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
  integer function helper() result(r)
    r = 200
  end function helper
  module procedure sub1
    if (arg%base_val /= 7) error stop 1
    if (helper() /= 200) error stop 5
    param%x = 10
    call sub2()
    if (param%x /= 10) error stop 2
  end procedure sub1
end submodule submodule_67_child

submodule (submodule_67_parent:submodule_67_child) submodule_67_grandchild
  implicit none
  type :: tParameters
    type(tBase) :: b
  end type tParameters
  type(tParameters) :: param
contains
  integer function helper() result(r)
    r = 300
  end function helper
  module subroutine sub2()
    param%b%a = 42
    if (param%b%a /= 42) error stop 3
    if (helper() /= 300) error stop 6
  end subroutine sub2
end submodule submodule_67_grandchild

program submodule_67
  use submodule_67_parent
  implicit none
  call init_parent()
  call sub1(param)
  if (get_parent_val() /= 107) error stop 4
end program submodule_67
