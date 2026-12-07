! Each malformed or unsupported OpenMP THREADPRIVATE directive is reported.
module otp_missing_list
    integer :: x
    !$omp threadprivate
end module

module otp_empty_list
    integer :: x
    !$omp threadprivate()
end module

module otp_unclosed_list
    integer :: x
    !$omp threadprivate(x
end module

module otp_trailing_text
    integer :: x
    !$omp threadprivate(x) extra
end module

module otp_empty_name
    integer :: x
    !$omp threadprivate(x,)
end module

module otp_undeclared
    integer :: x
    !$omp threadprivate(y)
end module

module otp_not_a_variable
    type :: t
        integer :: x
    end type
    !$omp threadprivate(t)
end module

module otp_parameter
    integer, parameter :: x = 1
    !$omp threadprivate(x)
end module

module otp_common_variable
    integer :: x
    common /otp_blk/ x
    !$omp threadprivate(x)
end module

subroutine otp_not_a_module_variable()
    integer :: x
    !$omp threadprivate(x)
end subroutine
