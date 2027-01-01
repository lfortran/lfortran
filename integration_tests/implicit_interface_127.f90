! Test procedure() with implicit interface: optional and non-optional dummy
! procedures, forwarding optional dummy procedures, and procedure(), pointer
! variables (associated and disassociated).
module implicit_interface_127_mod
  implicit none
  integer :: call_count = 0
contains
  subroutine initialize(extra)
    procedure(), optional :: extra
    if (present(extra)) call extra()
  end subroutine initialize

  subroutine finalize(extra)
    procedure() :: extra
    call extra()
  end subroutine finalize

  subroutine run_driver(load_tests, extra_init, extra_fin)
    procedure() :: load_tests
    procedure(), optional :: extra_init
    procedure(), optional :: extra_fin
    call initialize(extra_init)
    call load_tests()
    if (present(extra_fin)) call finalize(extra_fin)
  end subroutine run_driver

  subroutine stub()
    call_count = call_count + 1
  end subroutine stub

  subroutine stub2()
    call_count = call_count + 10
  end subroutine stub2

  subroutine call_with_arg(cb, n)
    procedure(), optional :: cb
    integer, intent(inout) :: n
    if (present(cb)) call cb(n)
  end subroutine call_with_arg
end module implicit_interface_127_mod

subroutine implicit_interface_127_ext_stub()
  use implicit_interface_127_mod, only: call_count
  call_count = call_count + 100
end subroutine implicit_interface_127_ext_stub

subroutine implicit_interface_127_ext_inc(n)
  integer, intent(inout) :: n
  n = n + 5
end subroutine implicit_interface_127_ext_inc

program implicit_interface_127
  use implicit_interface_127_mod
  implicit none
  external :: implicit_interface_127_ext_stub, implicit_interface_127_ext_inc
  procedure(), pointer :: extra_init => null()
  procedure(), pointer :: extra_fin => null()
  integer :: n

  ! Omitted optional procedure() dummy
  call initialize()
  if (call_count /= 0) error stop 1

  ! Module procedure passed to optional and non-optional procedure() dummies
  call initialize(stub)
  if (call_count /= 1) error stop 2
  call finalize(stub2)
  if (call_count /= 11) error stop 3

  ! Keyword argument with procedure(), optional dummy
  call initialize(extra=stub)
  if (call_count /= 12) error stop 4

  ! Unassociated procedure(), pointer passed to optional non-pointer dummy
  if (associated(extra_init)) error stop 5
  call run_driver(stub, extra_init, extra_fin)
  if (call_count /= 13) error stop 6

  ! Associated procedure(), pointer passed to optional procedure() dummies
  extra_init => stub2
  extra_fin => implicit_interface_127_ext_stub
  if (.not. associated(extra_init)) error stop 7
  call run_driver(stub, extra_init, extra_fin)
  if (call_count /= 124) error stop 8

  ! Internal subroutine passed to procedure(), optional dummy
  call initialize(int_stub)
  if (call_count /= 1124) error stop 9

  ! External procedure with arguments passed to procedure(), optional dummy
  n = 10
  call call_with_arg(implicit_interface_127_ext_inc, n)
  if (n /= 15) error stop 10
  call call_with_arg(n=n)
  if (n /= 15) error stop 11

  ! Nullify procedure(), pointer
  nullify(extra_init)
  if (associated(extra_init)) error stop 12

  print *, call_count, n
contains
  subroutine int_stub()
    call_count = call_count + 1000
  end subroutine int_stub
end program implicit_interface_127
