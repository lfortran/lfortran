module submodule_68_m2
  use submodule_68_tables
  use submodule_68_m1
  implicit none
  private
  type(t_table) :: tbl_m2 = t_table(20)
  interface
    module subroutine s2()
    end subroutine
  end interface
  public :: s2
end module
