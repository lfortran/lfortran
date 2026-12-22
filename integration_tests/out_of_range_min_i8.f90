program repro_out_of_range_i8
  implicit none
  integer(8) :: x, mold
  logical :: r_res

  ! Nearby passing controls
  if (out_of_range(0_8, 0_8)) error stop 10
  if (out_of_range(-huge(0_8), 0_8)) error stop 20
  if (out_of_range(huge(0_8), 0_8)) error stop 30

  ! Runtime nonnegative controls must not be folded away.
  mold = 0_8
  x = 0_8
  if (out_of_range(x, mold)) then
    print *, "runtime out_of_range(0_8, 0_8) expected .false."
    error stop 11
  end if
  x = huge(0_8)
  if (out_of_range(x, mold)) then
    print *, "runtime out_of_range(huge(0_8), 0_8) expected .false."
    error stop 12
  end if
  x = -huge(0_8)
  if (out_of_range(x, mold)) then
    print *, "runtime out_of_range(-huge(0_8), 0_8) expected .false."
    error stop 13
  end if

  ! The minimum 64-bit integer is -huge(0_8) - 1_8 (-9223372036854775808_8).
  ! It fits in integer(8), so out_of_range must return .false.

  ! Runtime check
  x = -huge(0_8) - 1_8
  r_res = out_of_range(x, mold)
  if (r_res .eqv. .true.) then
    print *, "runtime out_of_range(-huge(0_8) - 1, 0_8) expected .false., got: ", r_res
    error stop 1
  end if

  ! Compile-time constant folding check
  block
    integer(8), parameter :: px = -huge(0_8) - 1_8
    logical, parameter :: c_res = out_of_range(px, 0_8)
    if (c_res .eqv. .true.) then
      print *, "compile-time out_of_range(-huge(0_8) - 1, 0_8) expected .false., got: ", c_res
      error stop 2
    end if
  end block

  print *, "All tests passed"
end program repro_out_of_range_i8
