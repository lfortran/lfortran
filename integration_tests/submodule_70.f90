module submodule_70_m
  implicit none
  interface
    module subroutine s1(res)
      integer, intent(out) :: res
    end subroutine
    module subroutine s2(res)
      integer, intent(out) :: res
    end subroutine
    module subroutine grand_sub(res)
      integer, intent(out) :: res
    end subroutine
  end interface
end module

submodule (submodule_70_m) sub_a
  implicit none
  interface
    module subroutine pass_init(res)
      integer, intent(out) :: res
    end subroutine
    module function pass_val() result(v)
      integer :: v
    end function
  end interface
contains
  module subroutine s1(res)
    integer, intent(out) :: res
    integer :: r
    call pass_init(r)
    res = r + pass_val()
  end subroutine
end submodule

submodule (submodule_70_m) sub_b
  implicit none
  interface
    module subroutine pass_init(res)
      integer, intent(out) :: res
    end subroutine
    module function pass_val() result(v)
      integer :: v
    end function
  end interface
contains
  module subroutine s2(res)
    integer, intent(out) :: res
    integer :: r
    call pass_init(r)
    res = r + pass_val()
  end subroutine
end submodule

submodule (submodule_70_m:sub_a) a_pass
  implicit none
contains
  module subroutine pass_init(res)
    integer, intent(out) :: res
    res = 10
  end subroutine
  module function pass_val() result(v)
    integer :: v
    v = 1
  end function
  module subroutine grand_sub(res)
    integer, intent(out) :: res
    integer :: r
    call pass_init(r)
    res = r + 100
  end subroutine
end submodule

submodule (submodule_70_m:sub_b) b_pass
  implicit none
contains
  module procedure pass_init
    res = 20
  end procedure
  module procedure pass_val
    v = 2
  end procedure
end submodule

program submodule_70
  use submodule_70_m
  implicit none
  integer :: r1, r2, rg
  call s1(r1)
  call s2(r2)
  call grand_sub(rg)
  if (r1 /= 11) error stop 1
  if (r2 /= 22) error stop 2
  if (rg /= 110) error stop 3
end program
