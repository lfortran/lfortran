module ignore_tkr_err_01_mod
  use, intrinsic :: iso_c_binding
  implicit none

  interface
    subroutine only_kind(x) bind(C)
      import
      !dir$ ignore_tkr (k)x
      real(c_float) :: x
    end subroutine only_kind

    subroutine only_dk(a) bind(C)
      import
      !dir$ ignore_tkr (dk)a
      real(c_float) :: a(*)
    end subroutine only_dk

    subroutine bad_value(x) bind(C)
      import
      !GCC$ attributes no_arg_check :: x
      real(c_float), value :: x
    end subroutine bad_value

    subroutine bad_nondummy(x) bind(C)
      import
      !dir$ ignore_tkr not_a_dummy
      real(c_float) :: x
    end subroutine bad_nondummy
  end interface
end module ignore_tkr_err_01_mod

program ignore_tkr_err_01
  use, intrinsic :: iso_c_binding
  use ignore_tkr_err_01_mod
  implicit none

  integer(c_int) :: iv
  integer(c_int) :: iarr(4)
  real(c_double) :: darr(4)

  ! (k) ignores kind only, so integer passed to real must fail
  call only_kind(iv)
  ! (k) ignores kind only, so array passed to scalar must fail
  call only_kind(darr)
  ! (dk) ignores rank and kind only, so integer array passed to real array must fail
  call only_dk(iarr)
end program ignore_tkr_err_01
