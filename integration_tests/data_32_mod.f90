module data_32_mod
  implicit none
  type :: dft_t
    character(len=20) :: name
    character(len=20) :: name2
    integer :: IDs(6)
  end type
  type(dft_t) :: dft_full(2)
  data dft_full(1)%name / 'PBE' /
  data dft_full(1)%name2 / 'none' /
  data dft_full(1)%IDs(1:6) / 1, 4, 3, 4, 0, 0 /
  data dft_full(2)%name / 'PW91' /
  data dft_full(2)%name2 / 'none' /
  data dft_full(2)%IDs(1:6) / 1, 4, 2, 2, 0, 0 /
end module
