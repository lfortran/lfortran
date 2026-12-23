module submodule_68_tables
  implicit none
  type :: t_table
    integer :: val = 42
  end type
end module

module submodule_68_m1
  use submodule_68_tables
  implicit none
  private
  type(t_table) :: tbl_m1 = t_table(10)
  interface
    module subroutine s1()
    end subroutine
  end interface
  public :: s1
end module
