! Test initializing procedure pointers with implicit interfaces:
! - module-scope procedure(), pointer :: p => sub (target in contains)
! - derived-type component default procedure(), pointer, nopass :: p => sub
!   (target in same module contains and use-associated from another module)
! - local procedure(), pointer :: p => sub (including implicit SAVE in sub)
! - passing initialized procedure(), pointer to external / procedure() dummies
! - procedure(integer), pointer :: p => fn
! - procedure(iface), pointer :: p => external_proc (issue #12877)
module implicit_interface_128_base
  implicit none
contains
  subroutine base_add(a, i1, i2)
    integer, intent(in) :: i1, i2
    real(8), intent(inout) :: a(i1:i2)
    a = a + 10.0d0
  end subroutine base_add
end module implicit_interface_128_base

module implicit_interface_128_mod
  use implicit_interface_128_base, only: base_add
  implicit none
  procedure(), pointer, public :: psub => my_sub
  procedure(), pointer, public :: pnull => null()
  procedure(integer), pointer, public :: pifn => my_fn

  type :: holder_t
    procedure(), pointer, nopass :: p => my_sub
    procedure(), pointer, nopass :: p_use => base_add
  end type holder_t
contains
  subroutine my_sub(a, n)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    a = a + 1.0d0
  end subroutine my_sub

  subroutine my_sub2(a, n)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    a = a * 2.0d0
  end subroutine my_sub2

  integer function my_fn(k)
    integer, intent(in) :: k
    my_fn = k + 10
  end function my_fn

  subroutine step_with_saved_ptr(a, n)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    procedure(), pointer :: p => my_sub
    call p(a, n)
    p => my_sub2
  end subroutine step_with_saved_ptr
end module implicit_interface_128_mod

module implicit_interface_128_cb
  implicit none
contains
  subroutine run_cb_ext(procname, a, n)
    external :: procname
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    call procname(a, n)
  end subroutine run_cb_ext

  subroutine run_cb_opt_ext(a, n, procname)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    external :: procname
    optional :: procname
    if (present(procname)) call procname(a, n)
  end subroutine run_cb_opt_ext

  subroutine run_cb_proc(procname, a, n)
    procedure() :: procname
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    call procname(a, n)
  end subroutine run_cb_proc
end module implicit_interface_128_cb

subroutine implicit_interface_128_ext_runner(procname, a, n)
  external :: procname
  integer, intent(in) :: n
  real(8), intent(inout) :: a(n)
  call procname(a, n)
end subroutine implicit_interface_128_ext_runner

integer function implicit_interface_128_twice(k)
  integer, intent(in) :: k
  implicit_interface_128_twice = 2 * k
end function implicit_interface_128_twice

program implicit_interface_128
  use implicit_interface_128_mod
  use implicit_interface_128_cb
  implicit none
  abstract interface
    integer function twice_iface(k)
      integer, intent(in) :: k
    end function twice_iface
  end interface
  external :: implicit_interface_128_ext_runner
  integer, external :: implicit_interface_128_twice
  procedure(), pointer :: ploc => my_sub
  procedure(twice_iface), pointer :: pext => implicit_interface_128_twice
  procedure(integer), pointer :: pext_imp => implicit_interface_128_twice
  type(holder_t) :: h
  real(8) :: x(3)

  x = [1.0d0, 2.0d0, 3.0d0]

  ! 1. Direct call to module-initialized procedure(), pointer
  call psub(x, 3)
  if (any(abs(x - [2.0d0, 3.0d0, 4.0d0]) > 1.0d-12)) error stop 1

  ! 2. Pass module-initialized procedure(), pointer to external / optional / procedure() dummies
  call run_cb_ext(psub, x, 3)
  if (any(abs(x - [3.0d0, 4.0d0, 5.0d0]) > 1.0d-12)) error stop 2

  call run_cb_opt_ext(x, 3, procname=psub)
  if (any(abs(x - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 3

  call run_cb_proc(psub, x, 3)
  if (any(abs(x - [5.0d0, 6.0d0, 7.0d0]) > 1.0d-12)) error stop 4

  ! 3. Pass module-initialized procedure(), pointer to external runner (implicit interface)
  call implicit_interface_128_ext_runner(psub, x, 3)
  if (any(abs(x - [6.0d0, 7.0d0, 8.0d0]) > 1.0d-12)) error stop 5

  ! 4. Pointer reassignment on initialized procedure(), pointer
  psub => my_sub2
  call run_cb_ext(psub, x, 3)
  if (any(abs(x - [12.0d0, 14.0d0, 16.0d0]) > 1.0d-12)) error stop 6

  ! 5. Local procedure(), pointer initialized to use-associated sub
  call ploc(x, 3)
  if (any(abs(x - [13.0d0, 15.0d0, 17.0d0]) > 1.0d-12)) error stop 7

  ! 6. Local procedure(), pointer with implicit SAVE inside a subroutine
  call step_with_saved_ptr(x, 3)
  if (any(abs(x - [14.0d0, 16.0d0, 18.0d0]) > 1.0d-12)) error stop 8
  call step_with_saved_ptr(x, 3)
  if (any(abs(x - [28.0d0, 32.0d0, 36.0d0]) > 1.0d-12)) error stop 9

  ! 7. Derived-type component default initialization (same-module and use-associated)
  call h%p(x, 3)
  if (any(abs(x - [29.0d0, 33.0d0, 37.0d0]) > 1.0d-12)) error stop 10
  call run_cb_ext(h%p, x, 3)
  if (any(abs(x - [30.0d0, 34.0d0, 38.0d0]) > 1.0d-12)) error stop 11
  call h%p_use(x, 1, 3)
  if (any(abs(x - [40.0d0, 44.0d0, 48.0d0]) > 1.0d-12)) error stop 12

  ! 8. Null-initialized procedure(), pointer
  if (associated(pnull)) error stop 13
  call run_cb_opt_ext(x, 3, procname=pnull)
  if (any(abs(x - [40.0d0, 44.0d0, 48.0d0]) > 1.0d-12)) error stop 14
  pnull => my_sub
  call pnull(x, 3)
  if (any(abs(x - [41.0d0, 45.0d0, 49.0d0]) > 1.0d-12)) error stop 15

  ! 9. Typed implicit-interface function pointer and external procedure targets (#12877)
  if (pifn(5) /= 15) error stop 16
  if (pext(3) /= 6) error stop 17
  if (pext_imp(4) /= 8) error stop 18

  print *, "ok", x, pifn(5), pext(3), pext_imp(4)
end program implicit_interface_128
