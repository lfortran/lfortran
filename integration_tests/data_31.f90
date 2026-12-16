module data_31_mod
  implicit none
  type :: dft_t
    character(len=20) :: name
    character(len=20) :: name2
    integer :: IDs(6)
  end type
  type(dft_t) :: dft_full(6)
  data dft_full(1)%name / 'PBE' /
  data dft_full(1)%name2 / 'none' /
  data dft_full(1)%IDs(1:6) / 1, 4, 3, 4, 0, 0 /
  data dft_full(2)%name / 'PW91' /
  data dft_full(2)%name2 / 'none' /
  data dft_full(2)%IDs(1:6) / 1, 4, 2, 2, 0, 0 /
  data dft_full(3)%name / 'BLYP' /
  data dft_full(3)%IDs(1:3) / 1, 3, 0 /
  data dft_full(3)%IDs(4:6) / 3, 0, 0 /
  data dft_full(4)%name / 'PZ' /
  data dft_full(4)%IDs / 6*7 /
  data dft_full(5)%name / 'SCAN' /
  data dft_full(5)%IDs / 9, 8, 7, 6, 5, 4 /
  data dft_full(6)%name / 'HSE' /
  data dft_full(6)%IDs(1) / 11 /
  data dft_full(6)%IDs(2) / 42 /
  data dft_full(6)%IDs(3:6) / 33, 44, 55, 66 /
  type :: inner_t
    character(len=8) :: tag
    integer :: val
  end type
  type :: outer_t
    type(inner_t) :: sub
    character(len=6) :: tags(2)
    type(inner_t) :: subs(2)
    character(len=4) :: code
  end type
  type(outer_t) :: mod_outer(3)
  ! Out-of-order DATA with character truncation and padding; element 2 uninitialized
  data mod_outer(3)%code / 'ABCDEF' /
  data mod_outer(1)%code / 'AB' /
  data mod_outer(1)%tags(1:2) / 'T1', 'T234567' /
  data mod_outer(1)%sub%tag / 'IN1' /
end module

program data_31
  use data_31_mod
  implicit none
  type(outer_t) :: tmp

  if (trim(dft_full(1)%name) /= 'PBE') error stop 1
  if (trim(dft_full(1)%name2) /= 'none') error stop 2
  if (any(dft_full(1)%IDs /= [1, 4, 3, 4, 0, 0])) error stop 3

  if (trim(dft_full(2)%name) /= 'PW91') error stop 4
  if (trim(dft_full(2)%name2) /= 'none') error stop 5
  if (any(dft_full(2)%IDs /= [1, 4, 2, 2, 0, 0])) error stop 6

  if (trim(dft_full(3)%name) /= 'BLYP') error stop 7
  if (any(dft_full(3)%IDs /= [1, 3, 0, 3, 0, 0])) error stop 8

  if (trim(dft_full(4)%name) /= 'PZ') error stop 9
  if (any(dft_full(4)%IDs /= [7, 7, 7, 7, 7, 7])) error stop 10

  if (trim(dft_full(5)%name) /= 'SCAN') error stop 11
  if (any(dft_full(5)%IDs /= [9, 8, 7, 6, 5, 4])) error stop 12

  if (trim(dft_full(6)%name) /= 'HSE') error stop 13
  if (any(dft_full(6)%IDs /= [11, 42, 33, 44, 55, 66])) error stop 14

  ! Out-of-order DATA, padding, truncation, and copying an uninitialized element
  if (mod_outer(1)%code /= 'AB  ') error stop 15
  if (mod_outer(3)%code /= 'ABCD') error stop 16
  if (mod_outer(1)%tags(1) /= 'T1    ') error stop 17
  if (mod_outer(1)%tags(2) /= 'T23456') error stop 18
  if (trim(mod_outer(1)%sub%tag) /= 'IN1') error stop 19
  tmp = mod_outer(2)
  tmp%code = 'OK'
  if (trim(tmp%code) /= 'OK') error stop 28

  ! Local SAVE persistence in a procedure
  call check_local_save(1)
  call check_local_save(2)
  call check_nested_local_save(1)
  call check_nested_local_save(2)
contains
  subroutine check_local_save(call_num)
    integer, intent(in) :: call_num
    type(dft_t) :: local_arr(2)
    data local_arr(1)%name / 'LOCAL1' /
    data local_arr(1)%IDs(1:6) / 10, 20, 30, 40, 50, 60 /
    data local_arr(2)%name / 'LOCAL2' /
    data local_arr(2)%IDs(1:6) / 1, 2, 3, 4, 5, 6 /
    if (call_num == 1) then
      if (trim(local_arr(1)%name) /= 'LOCAL1') error stop 21
      if (any(local_arr(1)%IDs /= [10, 20, 30, 40, 50, 60])) error stop 22
      if (trim(local_arr(2)%name) /= 'LOCAL2') error stop 23
      if (any(local_arr(2)%IDs /= [1, 2, 3, 4, 5, 6])) error stop 24
      local_arr(1)%name = 'CHANGED'
      local_arr(1)%IDs(1) = 99
    else
      if (trim(local_arr(1)%name) /= 'CHANGED') error stop 25
      if (local_arr(1)%IDs(1) /= 99) error stop 26
      if (trim(local_arr(2)%name) /= 'LOCAL2') error stop 27
    end if
  end subroutine

  subroutine check_nested_local_save(call_num)
    integer, intent(in) :: call_num
    type(outer_t) :: arr(2), local_tmp
    data arr(1)%code / 'XY' /
    if (call_num == 1) then
      if (arr(1)%code /= 'XY  ') error stop 31
      local_tmp = arr(2)
      local_tmp%code = 'Z'
      if (trim(local_tmp%code) /= 'Z') error stop 32
      arr(1)%code = 'MOD1'
      arr(1)%sub%tag = 'SAVED'
      arr(1)%tags(1) = 'TAG1'
    else
      if (arr(1)%code /= 'MOD1') error stop 33
      if (trim(arr(1)%sub%tag) /= 'SAVED') error stop 34
      if (trim(arr(1)%tags(1)) /= 'TAG1') error stop 35
    end if
  end subroutine
end program
