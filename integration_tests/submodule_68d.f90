submodule (submodule_68_m1) shared_name
  implicit none
  integer :: local_val = 100
  interface
    module subroutine sub1()
    end subroutine
  end interface
contains
  subroutine helper(x)
    integer, intent(inout) :: x
    x = x + local_val
  end subroutine
  module subroutine s1()
    call sub1()
  end subroutine
end submodule
