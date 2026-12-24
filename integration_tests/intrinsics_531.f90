program intrinsics_531
  ! A specific intrinsic function passed as an actual argument beside a user
  ! procedure with the name the compiler uses for its wrapper
  implicit none

  intrinsic :: iabs
  call xub(iabs, -99, 99)
  call xub(lcompilers_specific_iabs, -99, 12345)

contains

  integer function lcompilers_specific_iabs(x)
    integer, intent(in) :: x
    lcompilers_specific_iabs = 12345
  end function

  subroutine xub(ifn, val, expected)
    interface
      integer function ifn(x)
        integer, intent(in) :: x
      end function
    end interface
    integer, intent(in) :: val, expected
    print *, ifn(val)
    if (ifn(val) /= expected) error stop
  end subroutine

end program
