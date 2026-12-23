module submodule_69_m1
  implicit none
  integer :: var_m1 = 1
  interface
    module subroutine s1()
    end subroutine
  end interface
end module

module submodule_69_m2
  use submodule_69_m1
  implicit none
  integer :: var_m2 = 2
  interface
    module subroutine s2()
    end subroutine
  end interface
end module

submodule (submodule_69_m1) shared_sub
  implicit none
  interface
    module subroutine sub1()
    end subroutine
  end interface
contains
  module subroutine s1()
    call sub1()
  end subroutine
end submodule

submodule (submodule_69_m2) shared_sub
  implicit none
  interface
    module subroutine sub2()
    end subroutine
  end interface
contains
  module subroutine s2()
    call sub2()
  end subroutine
end submodule

submodule (submodule_69_m1:shared_sub) shared_grand
  implicit none
contains
  module subroutine sub1()
    if (var_m1 /= 1) error stop 1
  end subroutine
end submodule

submodule (submodule_69_m2:shared_sub) shared_grand
  implicit none
contains
  module subroutine sub2()
    if (var_m2 /= 2) error stop 2
  end subroutine
end submodule

program submodule_69
  use submodule_69_m1
  use submodule_69_m2
  implicit none
  call s1()
  call s2()
end program
