module submodule_65_p
  implicit none
  integer, parameter :: k = 1
  integer :: v = 10
  interface
    module subroutine sub1()
    end subroutine sub1
  end interface
contains
  integer function parent_sum() result(r)
    r = k + v
  end function parent_sum
end module submodule_65_p
