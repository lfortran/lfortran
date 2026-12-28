module bindc_same_name_01_mod
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_int64_t, c_intptr_t
  implicit none

  interface
    function system_time(tloc) bind(c, name="time")
      import :: c_ptr, c_int64_t
      type(c_ptr), value :: tloc
      integer(c_int64_t) :: system_time
    end function system_time

    subroutine c_free_ptr(p) bind(c, name="free")
      import :: c_ptr
      type(c_ptr), value :: p
    end subroutine c_free_ptr
  end interface

contains

  function timestamp_from_int() result(epoch)
    integer(c_int64_t) :: epoch
    interface
      function c_time(tloc) bind(c, name="time")
        import :: c_int64_t, c_intptr_t
        integer(c_intptr_t), intent(in), value :: tloc
        integer(c_int64_t) :: c_time
      end function c_time
    end interface
    epoch = c_time(0_c_intptr_t)
  end function timestamp_from_int

  function timestamp_from_ptr() result(epoch)
    integer(c_int64_t) :: epoch
    epoch = system_time(c_null_ptr)
  end function timestamp_from_ptr

  subroutine test_free_both()
    interface
      subroutine c_free_int(p) bind(c, name="free")
        import :: c_intptr_t
        integer(c_intptr_t), intent(in), value :: p
      end subroutine c_free_int
    end interface
    call c_free_ptr(c_null_ptr)
    call c_free_int(0_c_intptr_t)
  end subroutine test_free_both

end module bindc_same_name_01_mod

program bindc_same_name_01
  use, intrinsic :: iso_c_binding, only: c_int64_t
  use bindc_same_name_01_mod, only: timestamp_from_int, timestamp_from_ptr, test_free_both
  implicit none
  integer(c_int64_t) :: t1, t2

  t1 = timestamp_from_ptr()
  t2 = timestamp_from_int()
  if (t1 <= 0_c_int64_t) error stop
  if (t2 <= 0_c_int64_t) error stop
  if (abs(t2 - t1) > 60_c_int64_t) error stop

  call test_free_both()
  print *, "ok"
end program bindc_same_name_01
