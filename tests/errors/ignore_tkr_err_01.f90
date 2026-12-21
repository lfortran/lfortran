module ignore_tkr_err_01_mod
  use, intrinsic :: iso_c_binding
  implicit none

  ! Non-procedure scope (module)
  !dir$ ignore_tkr x_mod

  interface
    subroutine only_kind(x) bind(C)
      import
      !dir$ ignore_tkr (k)x
      real(c_float) :: x
    end subroutine only_kind

    subroutine only_kind_arr(a) bind(C)
      import
      !dir$ ignore_tkr (k)a
      real(c_float) :: a(*)
    end subroutine only_kind_arr

    subroutine only_kind_2d(a)
      import
      !dir$ ignore_tkr (k)a
      real(c_float) :: a(:,:)
    end subroutine only_kind_2d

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

    subroutine bad_assumed_shape(a)
      import
      !GCC$ attributes no_arg_check :: a
      real(c_float) :: a(:)
    end subroutine bad_assumed_shape

    subroutine bad_alloc_ptr(a, p)
      import
      !dir$ ignore_tkr a, p
      real(c_float), allocatable :: a(:)
      real(c_float), pointer :: p(:)
    end subroutine bad_alloc_ptr

    subroutine bad_syntax(x) bind(C)
      import
      !GCC$ attributes no_arg_check x
      !GCC$ attributes no_arg_check ::
      !dir$ ignore_tkr (k x
      !dir$ ignore_tkr (q) x
      !dir$ ignore_tkr () x
      !dir$ ignore_tkr (k) x,
      real(c_float) :: x
    end subroutine bad_syntax
  end interface
end module ignore_tkr_err_01_mod

block data ignore_tkr_err_bd
  !dir$ ignore_tkr bd_var
  integer :: bd_var
  common /bd_c/ bd_var
end block data ignore_tkr_err_bd

program ignore_tkr_err_01
  use, intrinsic :: iso_c_binding
  use ignore_tkr_err_01_mod
  implicit none

  ! Non-procedure scope (program)
  !GCC$ attributes no_arg_check :: iv

  integer(c_int) :: iv
  integer(c_int) :: iarr(4)
  real(c_double) :: dval, darr(4)
  class(*), allocatable :: upoly

  ! Non-procedure scope (block)
  block
    !dir$ ignore_tkr blk_var
    integer :: blk_var
    blk_var = 0
  end block

  ! (k) ignores kind only, so integer passed to real must fail
  call only_kind(iv)
  ! (k) ignores kind only, so array passed to scalar must fail
  call only_kind(darr)
  ! (k) ignores kind only, so scalar passed to array must fail
  call only_kind_arr(dval)
  ! (k) ignores kind only, so 1D passed to 2D assumed-shape must fail
  call only_kind_2d(darr)
  ! (k) ignores kind only, so class(*) passed to real must fail
  call only_kind(upoly)
  ! (dk) ignores rank and kind only, so integer array passed to real array must fail
  call only_dk(iarr)
end program ignore_tkr_err_01
