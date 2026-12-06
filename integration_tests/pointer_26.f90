program pointer_26
  implicit none

  ! 1D real(4) pointer + real(8) array (both operand orders)
  real(4), target :: s(2)
  real(4), pointer :: sp(:)
  real(8), target :: dt(2)
  real(8), pointer :: dp(:)
  real(8) :: d(2)
  real(8), allocatable :: da(:)
  complex(8) :: c(2)

  ! 1D integer(4) pointer + integer(8) array
  integer(4), target :: i4(2)
  integer(4), pointer :: ip(:)
  integer(8) :: i8(2)

  ! 3D real(4) pointer arrays + real(8) scalar (GEOS-Chem Classic pattern)
  real(4), pointer :: a(:,:,:), b(:,:,:)
  real(8) :: fact

  s = [1.0_4, 2.0_4]
  sp => s
  d = [10.0_8, 20.0_8]
  d = d + sp
  if (any(abs(d - [11.0_8, 22.0_8]) > 1.0e-12_8)) error stop 1

  d = sp + d
  if (any(abs(d - [12.0_8, 24.0_8]) > 1.0e-12_8)) error stop 2

  ! Associate name of another kind
  d = [10.0_8, 10.0_8]
  associate (q => s)
    d = d * q
  end associate
  if (any(abs(d - [10.0_8, 20.0_8]) > 1.0e-12_8)) error stop 3

  ! Integer pointer of another kind (both operand orders)
  i4 = [3_4, 4_4]
  ip => i4
  i8 = [100_8, 200_8]
  i8 = i8 + ip
  if (any(i8 /= [103_8, 204_8])) error stop 4

  i8 = ip + i8
  if (any(i8 /= [106_8, 208_8])) error stop 5

  ! Reverse pointer direction: real(8) pointer + real(4) array
  dt = [5.0_8, 6.0_8]
  dp => dt
  dp = dp + s
  if (any(abs(dp - [6.0_8, 8.0_8]) > 1.0e-12_8)) error stop 6

  ! Allocatable real(8) array + real(4) pointer array
  allocate(da(2))
  da = [10.0_8, 20.0_8]
  da = da + sp
  if (any(abs(da - [11.0_8, 22.0_8]) > 1.0e-12_8)) error stop 7
  deallocate(da)

  ! Mixed type + kind: complex(8) + real(4) pointer, real(8) + integer(4) pointer
  c = [(1.0_8, 2.0_8), (3.0_8, 4.0_8)]
  c = c + sp
  if (any(abs(c - [(2.0_8, 2.0_8), (5.0_8, 4.0_8)]) > 1.0e-12_8)) error stop 8

  d = [10.0_8, 20.0_8]
  d = d + ip
  if (any(abs(d - [13.0_8, 24.0_8]) > 1.0e-12_8)) error stop 9

  ! 3D pointer arrays with real(8) scalar factor
  allocate(a(2, 2, 2), b(2, 2, 2))
  a = 1.0_4
  b = 2.0_4
  fact = 3.0_8
  a = a + (b * fact)
  if (any(abs(a - 7.0_4) > 1.0e-5_4)) error stop 10

  a = (fact * b) + a
  if (any(abs(a - 13.0_4) > 1.0e-5_4)) error stop 11
  deallocate(a, b)

  print *, "ok"
end program
