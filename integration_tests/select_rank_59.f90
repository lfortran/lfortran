module select_rank_59_mod
  implicit none
contains

  subroutine sink_1d(buf, dims, expected)
    integer(8), intent(in), dimension(*) :: dims
    real(8), intent(in), dimension(dims(1)), target :: buf
    real(8), intent(in) :: expected(:)
    if (size(buf) /= size(expected)) error stop 1
    if (any(buf /= expected)) error stop 2
  end subroutine sink_1d

  subroutine sink_2d(buf, dims, expected)
    integer(8), intent(in), dimension(*) :: dims
    real(8), intent(in), dimension(dims(1), dims(2)), target :: buf
    real(8), intent(in) :: expected(:)
    if (size(buf) /= size(expected)) error stop 3
    if (any(reshape(buf, [size(buf)]) /= expected)) error stop 4
  end subroutine sink_2d

  subroutine sink_3d(buf, dims, expected)
    integer(8), intent(in), dimension(*) :: dims
    real(8), intent(in), dimension(dims(1), dims(2), dims(3)), target :: buf
    real(8), intent(in) :: expected(:)
    if (size(buf) /= size(expected)) error stop 5
    if (any(reshape(buf, [size(buf)]) /= expected)) error stop 6
  end subroutine sink_3d

  subroutine sink_4d(buf, dims, expected)
    integer(8), intent(in), dimension(*) :: dims
    real(8), intent(in), dimension(dims(1), dims(2), dims(3), dims(4)), target :: buf
    real(8), intent(in) :: expected(:)
    if (size(buf) /= size(expected)) error stop 7
    if (any(reshape(buf, [size(buf)]) /= expected)) error stop 8
  end subroutine sink_4d

  subroutine sink_5d(buf, dims, expected)
    integer(8), intent(in), dimension(*) :: dims
    real(8), intent(in), dimension(dims(1), dims(2), dims(3), dims(4), dims(5)), target :: buf
    real(8), intent(in) :: expected(:)
    if (size(buf) /= size(expected)) error stop 9
    if (any(reshape(buf, [size(buf)]) /= expected)) error stop 10
  end subroutine sink_5d

  subroutine writer(dataset, expected)
    real(8), intent(in), dimension(..) :: dataset
    real(8), intent(in) :: expected(:)
    integer(8) :: sh(rank(dataset))
    sh = int(shape(dataset), 8)
    select rank (dataset)
      rank (1)
        call sink_1d(dataset, int(sh, 8), expected)
      rank (2)
        call sink_2d(dataset, int(sh, 8), expected)
      rank (3)
        call sink_3d(dataset, int(sh, 8), expected)
      rank (4)
        call sink_4d(dataset, int(sh, 8), expected)
      rank (5)
        call sink_5d(dataset, int(sh, 8), expected)
      rank default
        error stop 99
    end select
  end subroutine writer

end module select_rank_59_mod

program select_rank_59
  use select_rank_59_mod
  implicit none
  real(8), target :: a1(6)
  real(8), pointer :: p1(:)
  real(8) :: a2(4, 5)
  real(8) :: a3(4, 3, 4)
  real(8) :: a4(2, 2, 2, 2)
  real(8) :: a5(2, 2, 2, 2, 2)
  integer :: i

  a1 = [(real(i, 8), i = 1, size(a1))]
  a2 = reshape([(real(i, 8), i = 1, size(a2))], shape(a2))
  a3 = reshape([(real(i, 8), i = 1, size(a3))], shape(a3))
  a4 = reshape([(real(i, 8), i = 1, size(a4))], shape(a4))
  a5 = reshape([(real(i, 8), i = 1, size(a5))], shape(a5))

  ! Contiguous arrays of rank 1..5
  call writer(a1, a1)
  call writer(a2, reshape(a2, [size(a2)]))
  call writer(a3, reshape(a3, [size(a3)]))
  call writer(a4, reshape(a4, [size(a4)]))
  call writer(a5, reshape(a5, [size(a5)]))

  ! Non-contiguous slices and pointer of rank 1..3
  p1 => a1(1:6:2)
  call writer(p1, [1.0d0, 3.0d0, 5.0d0])
  call writer(a1(1:6:2), [1.0d0, 3.0d0, 5.0d0])
  call writer(a2(1:4:2, 2:5:2), reshape(a2(1:4:2, 2:5:2), [4]))
  call writer(a3(1:4:2, 2:3, 1:4:2), reshape(a3(1:4:2, 2:3, 1:4:2), [8]))

  print *, "ok"
end program select_rank_59
