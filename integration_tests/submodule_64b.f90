module submodule_64_p
  implicit none
  type :: tBase
    integer :: a
  end type tBase
  interface
    module subroutine sub1()
    end subroutine sub1
  end interface
end module submodule_64_p
