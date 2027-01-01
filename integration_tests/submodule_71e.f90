submodule (submodule_71_m:sub_a) a_pass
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
