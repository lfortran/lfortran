module ignore_tkr_01_mod
    use iso_c_binding
    implicit none

    integer, save :: g_omp_var

    interface
        subroutine c_buf(buf, n) bind(C)
            import :: c_float, c_int32_t
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end subroutine c_buf
    end interface

contains

    subroutine omp_and_directives(a, b, n)
        real(c_float), intent(in) :: a(*)
        real(c_double), intent(in) :: b(:)
        !$omp threadprivate( &
        !$omp   g_omp_var)
        !DIR$ ignore_tkr (tkr) a
        !DIR$ ignore_tkr (m) b
        integer(c_int32_t), intent(in) :: n
        call c_buf(a, n)
        call c_buf(b, n)
    end subroutine omp_and_directives

    subroutine ignore_tkr_a_and_d(a, b, n)
        real(c_float), intent(in) :: a(*)
        real(c_double), intent(in) :: b(:)
        !DIR$ ignore_tkr (a) a
        !DIR$ ignore_tkr (d) b
        integer(c_int32_t), intent(in) :: n
        call c_buf(a, n)
        call c_buf(b, n)
    end subroutine ignore_tkr_a_and_d

end module ignore_tkr_01_mod
