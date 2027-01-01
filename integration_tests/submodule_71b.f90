module submodule_71_m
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
