
module ignore_tkr_01_mod
use, intrinsic :: iso_c_binding, only: c_alert
use, intrinsic :: iso_c_binding, only: c_associated
use, intrinsic :: iso_c_binding, only: c_backspace
use, intrinsic :: iso_c_binding, only: c_bool
use, intrinsic :: iso_c_binding, only: c_carriage_return
use, intrinsic :: iso_c_binding, only: c_char
use, intrinsic :: iso_c_binding, only: c_double
use, intrinsic :: iso_c_binding, only: c_double_complex
use, intrinsic :: iso_c_binding, only: c_f_pointer
use, intrinsic :: iso_c_binding, only: c_f_procpointer
use, intrinsic :: iso_c_binding, only: c_float
use, intrinsic :: iso_c_binding, only: c_float_complex
use, intrinsic :: iso_c_binding, only: c_form_feed
use, intrinsic :: iso_c_binding, only: c_funloc
use, intrinsic :: iso_c_binding, only: c_funptr
use, intrinsic :: iso_c_binding, only: c_horizontal_tab
use, intrinsic :: iso_c_binding, only: c_int
use, intrinsic :: iso_c_binding, only: c_int16_t
use, intrinsic :: iso_c_binding, only: c_int32_t
use, intrinsic :: iso_c_binding, only: c_int64_t
use, intrinsic :: iso_c_binding, only: c_int8_t
use, intrinsic :: iso_c_binding, only: c_int_fast16_t
use, intrinsic :: iso_c_binding, only: c_int_fast32_t
use, intrinsic :: iso_c_binding, only: c_int_fast64_t
use, intrinsic :: iso_c_binding, only: c_int_fast8_t
use, intrinsic :: iso_c_binding, only: c_int_least16_t
use, intrinsic :: iso_c_binding, only: c_int_least32_t
use, intrinsic :: iso_c_binding, only: c_int_least64_t
use, intrinsic :: iso_c_binding, only: c_int_least8_t
use, intrinsic :: iso_c_binding, only: c_intmax_t
use, intrinsic :: iso_c_binding, only: c_intptr_t
use, intrinsic :: iso_c_binding, only: c_loc
use, intrinsic :: iso_c_binding, only: c_long
use, intrinsic :: iso_c_binding, only: c_long_double
use, intrinsic :: iso_c_binding, only: c_long_double_complex
use, intrinsic :: iso_c_binding, only: c_long_long
use, intrinsic :: iso_c_binding, only: c_new_line
use, intrinsic :: iso_c_binding, only: c_null_char
use, intrinsic :: iso_c_binding, only: c_null_funptr
use, intrinsic :: iso_c_binding, only: c_null_ptr
use, intrinsic :: iso_c_binding, only: c_ptr
use, intrinsic :: iso_c_binding, only: c_ptrdiff_t
use, intrinsic :: iso_c_binding, only: c_short
use, intrinsic :: iso_c_binding, only: c_signed_char
use, intrinsic :: iso_c_binding, only: c_size_t
use, intrinsic :: iso_c_binding, only: c_sizeof
use, intrinsic :: iso_c_binding, only: c_vertical_tab
implicit none
integer(4) :: g_omp_var
interface
    subroutine c_buf(buf, n) bind(c)
        real(4), dimension(*), intent(in) :: buf
        !dir$ ignore_tkr (tkr) buf
        integer(4), value :: n
    end subroutine c_buf
end interface

contains

subroutine ignore_tkr_a_and_d(a, b, n)
    real(4), dimension(*), intent(in) :: a
    !dir$ ignore_tkr (tkrd) a
    real(8), dimension(:), intent(in) :: b
    !dir$ ignore_tkr (d) b
    integer(4), intent(in) :: n
    call c_buf(a, n)
    call c_buf(b, n)
end subroutine ignore_tkr_a_and_d

subroutine omp_and_directives(a, b, n)
    real(4), dimension(*), intent(in) :: a
    !dir$ ignore_tkr (tkr) a
    real(8), dimension(:), intent(in) :: b
    !dir$ ignore_tkr (d) b
    integer(4), intent(in) :: n
    call c_buf(a, n)
    call c_buf(b, n)
end subroutine omp_and_directives

end module ignore_tkr_01_mod

