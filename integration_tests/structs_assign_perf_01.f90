program structs_assign_perf_01
  use iso_fortran_env, only: real64
  implicit none

  type :: vec_t
    real(real64) :: v(8)
  end type

  type :: nested_t
    type(vec_t) :: inner
    real(real64) :: scale
    integer :: tag(4)
  end type

  call test_partial_component_read()
  call test_full_struct_read()
  call test_nested_struct_assign()
  call test_dummy_arg_partial_read()

contains

  subroutine test_partial_component_read()
    integer, parameter :: n = 1000
    type(vec_t) :: a, b, c
    integer :: i
    real(real64) :: s, expected

    a%v = 1.0_real64
    b%v = 2.0_real64
    c%v = 3.0_real64
    s = 0.0_real64

    do i = 1, n
      c = a
      a%v(1) = c%v(1) + b%v(1)
      s = s + c%v(1)
    end do

    ! sum_{i=0}^{n-1} (1 + 2*i) = n^2
    expected = real(n, real64) * real(n, real64)
    if (abs(s - expected) > 1.0e-9_real64) error stop 1
    if (abs(a%v(1) - (1.0_real64 + 2.0_real64 * real(n, real64))) > 1.0e-9_real64) error stop 2
    if (abs(a%v(8) - 1.0_real64) > 1.0e-12_real64) error stop 3
    if (abs(c%v(8) - 1.0_real64) > 1.0e-12_real64) error stop 4
  end subroutine

  subroutine test_full_struct_read()
    type(vec_t) :: a, c
    integer :: i
    real(real64) :: total

    do i = 1, 8
      a%v(i) = real(i, real64) * 1.5_real64
    end do
    c%v = 0.0_real64

    c = a
    a%v = -1.0_real64

    total = 0.0_real64
    do i = 1, 8
      if (abs(c%v(i) - real(i, real64) * 1.5_real64) > 1.0e-12_real64) error stop 5
      total = total + c%v(i)
    end do
    if (abs(total - 54.0_real64) > 1.0e-12_real64) error stop 6
  end subroutine

  subroutine test_nested_struct_assign()
    type(nested_t) :: x, y
    integer :: i
    real(real64) :: s

    x%inner%v = 2.0_real64
    x%scale = 0.5_real64
    x%tag = [10, 20, 30, 40]
    y%inner%v = 0.0_real64
    y%scale = 0.0_real64
    y%tag = 0

    s = 0.0_real64
    do i = 1, 50
      y = x
      x%inner%v(1) = y%inner%v(1) + y%scale
      s = s + y%inner%v(1)
    end do

    ! sum_{k=0}^{49} (2.0 + 0.5*k) = 50*2 + 0.5*(49*50/2) = 100 + 612.5 = 712.5
    if (abs(s - 712.5_real64) > 1.0e-9_real64) error stop 7
    if (any(y%tag /= [10, 20, 30, 40])) error stop 8
    if (abs(y%inner%v(8) - 2.0_real64) > 1.0e-12_real64) error stop 9
  end subroutine

  subroutine kernel_dummy(a, b, s, n)
    type(vec_t), intent(inout) :: a
    type(vec_t), intent(in) :: b
    real(real64), intent(inout) :: s
    integer, intent(in) :: n
    type(vec_t) :: c
    integer :: i

    c%v = 3.0_real64
    do i = 1, n
      c = a
      a%v(1) = c%v(1) + b%v(1)
      s = s + c%v(1)
    end do
  end subroutine

  subroutine test_dummy_arg_partial_read()
    type(vec_t) :: a, b
    real(real64) :: s

    a%v = 1.0_real64
    b%v = 2.0_real64
    s = 0.0_real64
    call kernel_dummy(a, b, s, 200)
    if (abs(s - 40000.0_real64) > 1.0e-9_real64) error stop 10
    if (abs(a%v(1) - 401.0_real64) > 1.0e-9_real64) error stop 11
    if (abs(a%v(5) - 1.0_real64) > 1.0e-12_real64) error stop 12
  end subroutine

end program structs_assign_perf_01
