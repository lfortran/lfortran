module submod_shadow_err_other
  implicit none
  integer :: use_var
  integer :: both_var
end module submod_shadow_err_other

module submod_shadow_err_parent
  implicit none
  type :: tParameters
    integer :: a
  end type tParameters
  integer :: param
  integer :: both_var
contains
  subroutine helper()
  end subroutine helper
end module submod_shadow_err_parent

submodule (submod_shadow_err_parent) submod_shadow_err_child
  use submod_shadow_err_other
  implicit none
  ! First local declarations shadow parent host-associated entities (valid)
  type :: tParameters
    integer :: x
  end type tParameters
  integer :: param
  ! Duplicate local declarations in the same submodule (invalid)
  type :: tParameters
    integer :: y
  end type tParameters
  integer :: param
  ! Redeclaring USE-associated entities in the same submodule (invalid)
  integer :: use_var
  integer :: both_var
contains
  subroutine helper()
  end subroutine helper
  ! Duplicate local procedure in the same submodule (invalid)
  subroutine helper()
  end subroutine helper
end submodule submod_shadow_err_child
