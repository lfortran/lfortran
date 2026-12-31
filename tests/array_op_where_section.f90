! `x(1:n)` is read in place in the WHERE construct, without a temporary
subroutine array_op_where_section(n, x)
implicit none
integer, intent(in) :: n
real, intent(inout) :: x(:)
where (x(1:n) > 0.0)
    x(1:n) = x(1:n)*2.0 + 1.0
end where
end subroutine
