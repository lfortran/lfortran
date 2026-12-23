      module directive_no_arg_check_03_mod
      use iso_c_binding
      implicit none
      contains

      subroutine copy_first_col1(src, dst)
      integer(c_int32_t), target :: src(*), dst(*)
cGCC$ attributes no_arg_check :: src,
     & dst
      integer(c_int32_t), pointer :: psrc, pdst
      call c_f_pointer(c_loc(src), psrc)
      call c_f_pointer(c_loc(dst), pdst)
      pdst = psrc
      end subroutine copy_first_col1

      subroutine copy_first_bang(src, dst)
      integer(c_int32_t), target :: src(*), dst(*)
!GCC$ attributes no_arg_check :: src, dst
      integer(c_int32_t), pointer :: psrc, pdst
      call c_f_pointer(c_loc(src), psrc)
      call c_f_pointer(c_loc(dst), pdst)
      pdst = psrc
      end subroutine copy_first_bang

      subroutine copy_first_star(src, dst)
      integer(c_int32_t), target :: src(*), dst(*)
*GCC$ attributes no_arg_check :: src, dst
      integer(c_int32_t), pointer :: psrc, pdst
      call c_f_pointer(c_loc(src), psrc)
      call c_f_pointer(c_loc(dst), pdst)
      pdst = psrc
      end subroutine copy_first_star

      end module directive_no_arg_check_03_mod

      program directive_no_arg_check_03
      use iso_c_binding
      use directive_no_arg_check_03_mod
      implicit none
      real(c_float) x(2), y(2), z
      integer(c_int32_t) a(2), b(2)

      x(1) = 3.25
      x(2) = 0.0
      y(1) = 0.0
      y(2) = 0.0
      call copy_first_col1(x, y)
      if (abs(y(1) - 3.25) .gt. 1.0e-6) error stop 1

      z = 0.0
      call copy_first_bang(x(1), z)
      if (abs(z - 3.25) .gt. 1.0e-6) error stop 2

      z = 0.0
      call copy_first_star(x(1), z)
      if (abs(z - 3.25) .gt. 1.0e-6) error stop 3

      a(1) = 123
      a(2) = 456
      b(1) = 0
      b(2) = 0
      call copy_first_col1(a, b)
      if (b(1) .ne. 123) error stop 4

      print *, "ok"
      end program directive_no_arg_check_03
