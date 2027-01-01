submodule (submodule_71_m) sub_b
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
