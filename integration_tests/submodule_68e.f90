submodule (submodule_68_m2) shared_name
  implicit none
  integer :: local_val = 200
  interface
    module subroutine sub2()
    end subroutine
  end interface
contains
  subroutine helper(x)
    integer, intent(inout) :: x
    x = x + local_val
  end subroutine
  module subroutine s2()
    call sub2()
  end subroutine
end submodule
