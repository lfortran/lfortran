subroutine array_op_where_section(n, x)
    real(4), dimension(:), pointer :: __libasr_created__array_section_
    real(4), dimension(:), pointer :: __libasr_created_real_binop_left_
    real(4), dimension(:), pointer :: __libasr_created_real_compare_left_
    integer(4), intent(in) :: n
    real(4), dimension(:), intent(inout) :: x
    __libasr_created_real_compare_left_ => x(1:n)
    __libasr_created_real_binop_left_ => x(1:n)
    __libasr_created__array_section_ => x(1:n)
    where (__libasr_created_real_compare_left_ > 0.00000000e+00)
        __libasr_created__array_section_ = __libasr_created_real_binop_left_*2.00000000e+00 + 1.00000000e+00
    end where
end subroutine array_op_where_section

