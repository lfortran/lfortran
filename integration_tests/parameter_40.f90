module parameter_40_mod
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  integer, parameter :: n_int = 512
  integer, parameter :: n_med = 1000
  integer, parameter :: n_large = 7021
  real(dp), parameter :: aatoau = 1.0_dp / 0.529177210903_dp

  integer :: i

  ! Issue #18658: scalar * implied-do array constructor (> 256 elements)
  integer, parameter :: v_int(n_int) = 2 * [(i, i = 1, n_int)]

  ! Array * scalar and other arithmetic ops (> 256 elements)
  integer, parameter :: v_int_rhs(n_med) = [(i, i = 1, n_med)] * 3 + 1

  ! Large real(dp) parameter array (vdwrad.f90 scale: 7021 elements)
  real(dp), parameter :: v_real_large(n_large) = &
    aatoau * [(real(i, dp) * 0.01_dp, i = 1, n_large)]

  ! Literal array constructor (> 256 elements) scaled by a real(dp) parameter
  real(dp), parameter :: v_lit(300) = aatoau * [ &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp, &
    1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp, 9.0_dp, 10.0_dp ]

  ! Complex scalar * array (> 256 elements)
  complex(dp), parameter :: v_cmplx(300) = &
    (2.0_dp, -1.0_dp) * [(cmplx(real(i, dp), 0.0_dp, dp), i = 1, 300)]

  ! Real ** integer scalar-array (> 256 elements)
  real(dp), parameter :: v_pow(300) = [(real(i, dp), i = 1, 300)] ** 2

  ! 2D reshaped parameter array (> 256 elements)
  real(dp), parameter :: v_2d(10, 30) = &
    2.5_dp * reshape([(real(i, dp), i = 1, 300)], [10, 30])

  ! Elementwise array + array and unary minus (> 256 elements)
  integer, parameter :: v_elem(n_int) = v_int + (-v_int) + 7
end module parameter_40_mod

program parameter_40
  use parameter_40_mod
  implicit none
  integer :: k

  if (size(v_int) /= n_int) error stop 1
  if (any(v_int /= 2 * [(k, k = 1, n_int)])) error stop 2

  if (size(v_int_rhs) /= n_med) error stop 3
  if (any(v_int_rhs /= [(3 * k + 1, k = 1, n_med)])) error stop 4

  if (size(v_real_large) /= n_large) error stop 5
  if (abs(v_real_large(1) - aatoau * 0.01_dp) > 1.0e-12_dp) error stop 6
  if (abs(v_real_large(n_large) - aatoau * real(n_large, dp) * 0.01_dp) > 1.0e-10_dp) error stop 7

  if (size(v_lit) /= 300) error stop 8
  if (abs(v_lit(1) - aatoau * 1.0_dp) > 1.0e-12_dp) error stop 9
  if (abs(v_lit(300) - aatoau * 10.0_dp) > 1.0e-12_dp) error stop 10

  if (abs(v_cmplx(1) - (2.0_dp, -1.0_dp)) > 1.0e-12_dp) error stop 11
  if (abs(v_cmplx(300) - (600.0_dp, -300.0_dp)) > 1.0e-10_dp) error stop 12

  if (abs(v_pow(1) - 1.0_dp) > 1.0e-12_dp) error stop 13
  if (abs(v_pow(300) - 90000.0_dp) > 1.0e-10_dp) error stop 14

  if (abs(v_2d(1, 1) - 2.5_dp) > 1.0e-12_dp) error stop 15
  if (abs(v_2d(10, 30) - 750.0_dp) > 1.0e-10_dp) error stop 16

  if (any(v_elem /= 7)) error stop 17

  print *, "ok"
end program parameter_40
