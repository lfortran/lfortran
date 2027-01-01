      module directive_ignore_tkr_02_mod
      use iso_c_binding
      implicit none
      contains

# ignored preprocessor line comment in fixed-form
      subroutine copy_sentinel_cont(src, dst)
      integer(c_int32_t), target :: src(*), dst(*)
cGCC$ attributes no_arg_check :: src,
cGCC$& dst
      integer(c_int32_t), pointer :: psrc, pdst
      call c_f_pointer(c_loc(src), psrc)
      call c_f_pointer(c_loc(dst), pdst)
      pdst = psrc
      end subroutine copy_sentinel_cont

      subroutine copy_indented_cont(src, dst)
      integer(c_int32_t), target :: src(*), dst(*)
        !DIR$ ignore_tkr (tkr) src, &
        !DIR$   (tkr) dst
      integer(c_int32_t), pointer :: psrc, pdst
      call c_f_pointer(c_loc(src), psrc)
      call c_f_pointer(c_loc(dst), pdst)
      pdst = psrc
      end subroutine copy_indented_cont

      end module directive_ignore_tkr_02_mod

      program directive_ignore_tkr_02
      use iso_c_binding
      use directive_ignore_tkr_02_mod
      implicit none
      real(c_float) x(2), y(2), z

      x(1) = 7.5
      x(2) = 0.0
      y(1) = 0.0
      y(2) = 0.0
      call copy_sentinel_cont(x, y)
      if (abs(y(1) - 7.5) .gt. 1.0e-6) error stop 1

      z = 0.0
      call copy_indented_cont(x(1), z)
      if (abs(z - 7.5) .gt. 1.0e-6) error stop 2

      print *, "ok"
      end program directive_ignore_tkr_02
