module implicit_interface_129_mod
  implicit none

  type :: pair_t
    integer :: x
    integer :: y
  end type

contains

  subroutine wrap_scalars(a, b, c, oa, ob, oc)
    integer, optional :: a
    real(8), optional :: b
    logical, optional :: c
    integer, intent(out) :: oa, ob, oc
    call check_opt_scalars(a, b, c, oa, ob, oc)
  end subroutine

  subroutine wrap_struct(d, osum)
    type(pair_t), optional :: d
    integer, intent(out) :: osum
    call check_opt_struct(d, osum)
  end subroutine

  subroutine wrap_arrays(arr, arr3, oa, oa3)
    integer, optional :: arr(:)
    integer, optional :: arr3(3)
    integer, intent(out) :: oa, oa3
    call check_opt_arrays(arr, arr3, oa, oa3)
  end subroutine

  subroutine wrap_chars(str, fstr, os, ofs)
    character(len=*), optional :: str
    character(len=4), optional :: fstr
    integer, intent(out) :: os, ofs
    call check_opt_chars(str, fstr, os, ofs)
  end subroutine

  integer function wrap_fn(a)
    integer, optional :: a
    integer, external :: check_opt_fn
    wrap_fn = check_opt_fn(a)
  end function

end module

program implicit_interface_129
  use implicit_interface_129_mod
  implicit none

  integer :: oa, ob, oc, osum, oa3, os, ofs
  type(pair_t) :: pval
  integer :: v(3), v3(3)

  ! 1. Intrinsic scalars
  call wrap_scalars(a=42, oa=oa, ob=ob, oc=oc)
  if (oa /= 42 .or. ob /= -1 .or. oc /= -1) error stop 1

  call wrap_scalars(b=7.0d0, c=.true., oa=oa, ob=ob, oc=oc)
  if (oa /= -1 .or. ob /= 7 .or. oc /= 1) error stop 2

  call wrap_scalars(c=.false., oa=oa, ob=ob, oc=oc)
  if (oa /= -1 .or. ob /= -1 .or. oc /= 0) error stop 3

  ! 2. Derived type
  pval = pair_t(10, 25)
  call wrap_struct(d=pval, osum=osum)
  if (osum /= 35) error stop 4

  call wrap_struct(osum=osum)
  if (osum /= -1) error stop 5

  ! 3. Arrays (assumed-shape and explicit-shape)
  v = [1, 2, 3]
  v3 = [10, 20, 30]
  call wrap_arrays(arr=v, oa=oa, oa3=oa3)
  if (oa /= 6 .or. oa3 /= -1) error stop 6

  call wrap_arrays(arr3=v3, oa=oa, oa3=oa3)
  if (oa /= -1 .or. oa3 /= 60) error stop 7

  call wrap_arrays(oa=oa, oa3=oa3)
  if (oa /= -1 .or. oa3 /= -1) error stop 8

  ! 4. Character strings (assumed-length and fixed-length)
  call wrap_chars(str="ABC", os=os, ofs=ofs)
  if (os /= 3065 .or. ofs /= -1) error stop 9

  call wrap_chars(fstr="DEFG", os=os, ofs=ofs)
  if (os /= -1 .or. ofs /= 4068) error stop 10

  call wrap_chars(os=os, ofs=ofs)
  if (os /= -1 .or. ofs /= -1) error stop 11

  ! 5. Implicit-interface function call
  if (wrap_fn(123) /= 123) error stop 12
  if (wrap_fn() /= -1) error stop 13

  print *, "ok"
end program
