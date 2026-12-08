program data_32
  use data_32_mod
  implicit none
  if (trim(dft_full(1)%name) /= 'PBE') error stop 1
  if (trim(dft_full(1)%name2) /= 'none') error stop 2
  if (any(dft_full(1)%IDs /= [1, 4, 3, 4, 0, 0])) error stop 3
  if (trim(dft_full(2)%name) /= 'PW91') error stop 4
  if (trim(dft_full(2)%name2) /= 'none') error stop 5
  if (any(dft_full(2)%IDs /= [1, 4, 2, 2, 0, 0])) error stop 6
end program
